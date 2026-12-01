#!/usr/bin/env python3
# Pasada diaria de prensa local/regional (mini PC). Lee catalogo.csv (filas
# estado=permitido), una petición por sitemap/RSS, pausa >= 5 s entre peticiones
# (por host y global), UA del proyecto, robots.txt comprobado al descubrir y de
# nuevo aquí. Guarda cada XML (gzip) con su sha256 y acumula titulares en
# salida/titulares_AAAAMMDD.tsv.
#   noticias / indice_noticias: titular del sitemap de noticias (news:title).
#   normal / indice: sitemap sin titulares: se toma el texto de la URL
#   (titulo_de=url), solo piezas con lastmod de los últimos 3 días
#                    (de un índice, los 2 sitemaps hijos
#                    con lastmod más reciente).
#   rss: título del item.
# Uso: python3 -I bajar.py catalogo.csv salida [pausa]
import csv, datetime, gzip, hashlib, os, re, sys, time, urllib.request
import email.utils, zoneinfo
import urllib.robotparser, urllib.parse
import xml.etree.ElementTree as ET

UA = "realidad-proyecto/0.1 (investigacion)"
cat, sal = sys.argv[1], sys.argv[2]
pausa = float(sys.argv[3]) if len(sys.argv) > 3 else 5
os.makedirs(sal + "/xml", exist_ok=True)
hoy = datetime.date.today()
tsv = f"{sal}/titulares_{hoy:%Y%m%d}.tsv"
vistos = set()
if os.path.exists(tsv):
    for l in open(tsv, encoding="utf-8").read().splitlines()[1:]:
        vistos.add(l.split("\t")[3])
nuevo = not os.path.exists(tsv)
out = open(tsv, "a", encoding="utf-8")
if nuevo:
    out.write("medio\tfecha\ttitulo\turl\tsha256_xml\ttitulo_de\tdominio\n")
rps = {}


def permitido(u):
    p = urllib.parse.urlparse(u)
    h = p.netloc
    if h not in rps:
        rp = urllib.robotparser.RobotFileParser(f"{p.scheme}://{h}/robots.txt")
        try:
            rp.read()
        except Exception:
            rp = None
        rps[h] = rp
        time.sleep(pausa)
    return rps[h] is None or rps[h].can_fetch(UA, u)


def get(u):
    time.sleep(pausa)
    d = urllib.request.urlopen(
        urllib.request.Request(u, headers={"User-Agent": UA}), timeout=60
    ).read(40_000_000)
    return gzip.decompress(d) if d[:2] == b"\x1f\x8b" else d


def tag(e):
    return e.tag.split("}")[-1]


def slug(u):
    s = urllib.parse.urlparse(u).path.rstrip("/").split("/")[-1]
    s = re.sub(r"\.(html?|php)$", "", s)
    s = re.sub(r"[_-]\d{5,}$", "", s)
    s = re.sub(r"\d{6,}", "", s)
    return re.sub(r"[-_]+", " ", s).strip()


def fecha_ok(s, dias=3):
    try:
        return (hoy - datetime.date.fromisoformat((s or "")[:10])).days <= dias
    except Exception:
        return True


total = 0


def guarda(r, u, datos):
    sha = hashlib.sha256(datos).hexdigest()
    nom = re.sub(r"\W+", "_", r["dominio"]) + f"_{hoy:%Y%m%d}_{sha[:8]}.xml.gz"
    gzip.open(f"{sal}/xml/{nom}", "wb").write(datos)
    open(f"{sal}/manifiesto_sha256.tsv", "a").write(
        f"{r['dominio']}\t{hoy}\t{sha}\t{u}\n"
    )
    return sha


def fecha_iso(f):
    """Fecha ISO (día, Europe/Madrid) de una fecha RFC 822 o ISO; sin horas."""
    f = (f or "").strip()
    if re.match(r"^[A-Za-z]{3}, \d", f):
        try:
            t = email.utils.parsedate_to_datetime(f)
            if t.tzinfo is not None:
                t = t.astimezone(zoneinfo.ZoneInfo("Europe/Madrid"))
            return t.date().isoformat()
        except Exception:
            return ""
    return f[:10]


def emite(r, fecha, tit, url, sha, de):
    global total
    fecha = fecha_iso(fecha)
    if not url or url in vistos or not tit:
        return
    vistos.add(url)
    total += 1
    out.write(
        "\t".join(
            [
                r["medio"],
                fecha,
                tit.replace("\t", " ").replace("\n", " "),
                url,
                sha,
                de,
                r["dominio"],
            ]
        )
        + "\n"
    )


def procesa(r, u, datos, tipo):
    sha = guarda(r, u, datos)
    raiz = ET.fromstring(datos)
    if tag(raiz) == "sitemapindex":
        return sha, raiz
    if tag(raiz) == "rss" or tag(raiz) == "feed":
        for it in raiz.iter():
            if tag(it) in ("item", "entry"):
                d = {tag(c): (c.text or "").strip() for c in it}
                url = d.get("link") or next(
                    (
                        c.get("href")
                        for c in it
                        if tag(c) == "link" and c.get("href")
                    ),
                    "",
                )
                emite(
                    r,
                    d.get("pubDate")
                    or d.get("published")
                    or d.get("updated")
                    or "",
                    d.get("title", ""),
                    url,
                    sha,
                    "rss",
                )
        return sha, None
    for it in raiz:
        d = {}
        for e in it.iter():
            d.setdefault(tag(e), (e.text or "").strip())
        url = d.get("loc")
        lm = d.get("publication_date") or d.get("lastmod")
        if d.get("title"):
            emite(r, lm, d["title"], url, sha, "sitemap")
        elif tipo in ("normal", "indice") and fecha_ok(lm):
            emite(r, lm, slug(url or ""), url, sha, "url")
    return sha, None


for r in csv.DictReader(open(cat, encoding="utf-8")):
    if r.get("estado") != "permitido" or not r.get("sitemap"):
        continue
    u = r["sitemap"]
    try:
        if not permitido(u):
            print("robots no permite", r["dominio"])
            continue
        datos = get(u)
        sha, idx = procesa(r, u, datos, r["tipo"])
        if idx is not None:
            hijos = []
            for s in idx:
                d = {tag(c): (c.text or "").strip() for c in s}
                hijos.append((d.get("lastmod", ""), d.get("loc", "")))
            for lm, h in sorted(hijos, reverse=True)[:2]:
                if h and permitido(h):
                    procesa(r, h, get(h), "normal")
    except Exception as e:
        print("fallo", r["dominio"], str(e)[:80])
    out.flush()
print("titulares nuevos", total)
