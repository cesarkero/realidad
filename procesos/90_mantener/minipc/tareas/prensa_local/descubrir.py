#!/usr/bin/env python3
# Descubre, para cada dominio de dominios.csv, qué dice su robots.txt y qué
# sitemap/RSS anuncia. No inventa URL: solo lo que el propio robots.txt (o la
# portada, si lo permite) enlaza. Una petición por vez, pausa >= 5 s por host,
# UA del proyecto. Sale: catalogo_descubierto.csv (estado: permitido /
# solo_a_mano) y un manifiesto con sha256 de cada robots.txt.
# Uso: python3 -I descubrir.py dominios.csv salida_dir [pausa]
import csv, hashlib, os, re, sys, time, urllib.request, urllib.robotparser
import xml.etree.ElementTree as ET

UA = "realidad-proyecto/0.1 (investigacion)"
ent, sal = sys.argv[1], sys.argv[2]
pausa = float(sys.argv[3]) if len(sys.argv) > 3 else 5
os.makedirs(sal + "/robots", exist_ok=True)


def get(u, lim=3_000_000):
    time.sleep(pausa)
    r = urllib.request.urlopen(
        urllib.request.Request(u, headers={"User-Agent": UA}), timeout=40
    )
    return r.read(lim), r.headers.get("Content-Type", "")


def clasifica(datos):
    try:
        raiz = ET.fromstring(datos)
    except Exception:
        return "no_xml", []
    t = raiz.tag.split("}")[-1]
    if t == "sitemapindex":
        return "indice", [
            (e.text or "").strip()
            for e in raiz.iter()
            if e.tag.split("}")[-1] == "loc"
        ]
    if t == "urlset":
        return (
            "noticias"
            if any(e.tag.split("}")[-1] == "title" for e in raiz.iter())
            else "normal"
        ), []
    return t, []


filas = []
for r in csv.DictReader(open(ent, encoding="utf-8")):
    d = r["dominio"].strip()
    f = dict(r)
    f.update(host="", robots="", tipo="", sitemap="", nota="", sha256_robots="")
    txt = None
    for host in (d, "www." + d if not d.startswith("www.") else d):
        try:
            datos, _ = get(f"https://{host}/robots.txt")
            txt = datos.decode("utf-8", "replace")
            f["host"] = host
            break
        except Exception as e:
            f["nota"] = f"robots: {str(e)[:60]}"
    if txt is None:
        f["robots"] = "sin_respuesta"
        f["estado"] = "solo_a_mano"
        filas.append(f)
        print(d, "sin respuesta", flush=True)
        continue
    f["sha256_robots"] = hashlib.sha256(txt.encode()).hexdigest()
    open(f"{sal}/robots/{d}.txt", "w").write(txt)
    rp = urllib.robotparser.RobotFileParser()
    rp.parse(txt.splitlines())
    sm = re.findall(r"(?im)^\s*sitemap:\s*(\S+)", txt)
    if not rp.can_fetch(UA, f"https://{f['host']}/"):
        f["robots"] = "veta_portada"
    else:
        f["robots"] = "permite"
    cand = sorted(
        sm,
        key=lambda u: 0 if "news" in u.lower() or "noticia" in u.lower() else 1,
    )
    cand = [u for u in cand if rp.can_fetch(UA, u)]
    if f["robots"] == "permite" and cand:
        u = cand[0]
        try:
            datos, _ = get(u)
            tipo, hijos = clasifica(datos)
            f["tipo"], f["sitemap"] = tipo, u
            if tipo == "indice":
                n = [
                    h
                    for h in hijos
                    if "news" in h.lower() or "noticia" in h.lower()
                ]
                f["nota"] = f"indice de {len(hijos)}; con 'news': {len(n)}"
                if n:
                    f["sitemap"], f["tipo"] = n[0], "indice_noticias"
        except Exception as e:
            f["nota"] = f"sitemap: {str(e)[:60]}"
            f["tipo"] = "error"
    elif f["robots"] == "permite":
        # sin sitemap anunciado: ¿RSS enlazado en la portada?
        try:
            datos, _ = get(f"https://{f['host']}/")
            h = datos.decode("utf-8", "replace")
            m = re.search(
                r'<link[^>]+type="application/(?:rss|'
                r'atom)\+xml"[^>]*href="([^"]+)"',
                h,
            ) or re.search(
                r'<link[^>]+href="([^"]+)"[^>]+type="application/(?:rss|'
                r'atom)\+xml"',
                h,
            )
            if m:
                u = m.group(1)
                u = u if u.startswith("http") else f"https://{f['host']}" + u
                if rp.can_fetch(UA, u):
                    f["tipo"], f["sitemap"] = "rss", u
        except Exception as e:
            f["nota"] = f"portada: {str(e)[:60]}"
    f["estado"] = "permitido" if f["sitemap"] else "solo_a_mano"
    filas.append(f)
    print(d, f["robots"], f["tipo"], f["sitemap"][:80], flush=True)
cols = [
    "dominio",
    "medio",
    "grupo",
    "ccaa",
    "provincias",
    "lengua",
    "host",
    "robots",
    "tipo",
    "sitemap",
    "estado",
    "nota",
    "sha256_robots",
]
with open(
    sal + "/catalogo_descubierto.csv", "w", newline="", encoding="utf-8"
) as g:
    w = csv.DictWriter(g, cols, extrasaction="ignore")
    w.writeheader()
    w.writerows(filas)
