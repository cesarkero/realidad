"""Extrae del volcado completo de Wikidata (JSON en bz2) lo que usa el proyecto.

Wikidata prohíbe en su robots.txt el SPARQL, la API y Special:EntityData para
programas; lo permitido es el volcado de dumps.wikimedia.org. Se lee en flujo,
sin descomprimir en disco (≈1,5 TB), y se guardan tres ficheros:

- personas.jsonl.gz: humanos (P31 Q5) con nacionalidad española (P27) o con
artículo en alguna Wikipedia de España o en Wikiquote en español. Etiquetas,
alias y descripción, enlaces y todas las declaraciones con sus
calificadores (sin referencias).
- parentesco.tsv.gz: todas las declaraciones de parentesco de cualquier humano
(P22, P25, P26, P451, P40, P3373, P1038 con su tipo P1039).
- etiquetas.tsv.gz: id, etiqueta (es, mul, en) y descripción en español de
todos los elementos, para nombrar lo que se cite.

Uso: python -I procesos/10_recoger/wikidata_extraer.py <volcado.json.bz2>
<carpeta> [--gb N]"""

import gzip
import hashlib
import json
import multiprocessing as mp
import os
import re
import sys
import threading
import time

import indexed_bzip2

ESPANA = {"Q29", "Q13474305", "Q80702"}
WIKIS = {
    "eswiki",
    "cawiki",
    "glwiki",
    "euwiki",
    "astwiki",
    "anwiki",
    "eswikiquote",
}
ENLACES = WIKIS | {"enwiki"}
IDIOMAS = ("es", "mul", "en", "ca", "gl", "eu")
PARENTESCO = ("P22", "P25", "P26", "P451", "P40", "P3373", "P1038")
RE_VALOR = re.compile(
    r'"(es|mul|en)":\{"language":"[^"]*","value":"((?:[^"\\]|\\.)*)"'
)


def _cadena(v):
    return json.loads('"' + v + '"').replace("\t", " ").replace("\n", " ")


def _etiquetas(linea):
    """Etiqueta y descripción sin analizar el JSON entero (casi todo se
    descarta)."""
    i = linea.find('"labels":')
    d = linea.find('"descriptions":', i)
    a = linea.find('"aliases":', d)
    lab = {
        m.group(1): m.group(2)
        for m in RE_VALOR.finditer(linea, i, d if d > 0 else len(linea))
    }
    des = ""
    if d > 0:
        for m in RE_VALOR.finditer(linea, d, a if a > 0 else len(linea)):
            if m.group(1) == "es":
                des = m.group(2)
                break
    eti = lab.get("es") or lab.get("mul") or lab.get("en") or ""
    return _cadena(eti) if eti else "", _cadena(des) if des else ""


def _valor(snak):
    if snak.get("snaktype") != "value":
        return None
    dv = snak["datavalue"]
    v = dv["value"]
    t = dv["type"]
    if t == "wikibase-entityid":
        return v.get("id")
    if t == "time":
        return v["time"]
    if t == "monolingualtext":
        return v["text"]
    if t == "quantity":
        return v["amount"]
    if t == "globecoordinate":
        return [v["latitude"], v["longitude"]]
    return v


def _declaraciones(claims):
    out = {}
    for p, lista in claims.items():
        vals = []
        for c in lista:
            if c.get("rank") == "deprecated":
                continue
            d = {"v": _valor(c["mainsnak"])}
            if c.get("rank") == "preferred":
                d["r"] = "p"
            if c.get("qualifiers"):
                d["q"] = {
                    qp: [_valor(s) for s in qs]
                    for qp, qs in c["qualifiers"].items()
                }
            vals.append(d)
        if vals:
            out[p] = vals
    return out


def _ids(claims, p):
    return {_valor(c["mainsnak"]) for c in claims.get(p, ())}


def trozo(datos):
    """Procesa un bloque de líneas; devuelve texto ya formateado de los tres
    ficheros."""
    eti, par, per = [], [], []
    n = 0
    for linea in datos.decode("utf-8").split("\n"):
        linea = linea.rstrip(",")
        if len(linea) < 3:
            continue
        n += 1
        j = linea.find('"id":"')
        qid = linea[j + 6 : linea.find('"', j + 6)]
        e, d = _etiquetas(linea)
        if e or d:
            eti.append(f"{qid}\t{e}\t{d}\n")
        if '"id":"Q5"' not in linea:
            continue
        x = json.loads(linea)
        cl = x.get("claims", {})
        if "Q5" not in _ids(cl, "P31"):
            continue
        for p in PARENTESCO:
            for c in cl.get(p, ()):
                if c.get("rank") == "deprecated":
                    continue
                v = _valor(c["mainsnak"])
                if not v:
                    continue
                tipo = ",".join(
                    filter(
                        None,
                        (
                            _valor(s)
                            for s in c.get("qualifiers", {}).get("P1039", ())
                        ),
                    )
                )
                par.append(f"{qid}\t{p}\t{v}\t{tipo}\t{c.get('rank', '')}\n")
        sl = x.get("sitelinks", {})
        if not (_ids(cl, "P27") & ESPANA or WIKIS & sl.keys()):
            continue
        per.append(
            json.dumps(
                {
                    "id": qid,
                    "etiquetas": {
                        k: x["labels"][k]["value"]
                        for k in IDIOMAS
                        if k in x.get("labels", {})
                    },
                    "alias": [
                        a["value"] for a in x.get("aliases", {}).get("es", [])
                    ],
                    "descripcion": x.get("descriptions", {})
                    .get("es", {})
                    .get("value"),
                    "enlaces": {k: sl[k]["title"] for k in ENLACES if k in sl},
                    "declaraciones": _declaraciones(cl),
                },
                ensure_ascii=False,
            )
            + "\n"
        )
    return n, "".join(eti), "".join(par), "".join(per)


def bloques(ruta, limite, cupo, progreso):
    f = indexed_bzip2.open(ruta, parallelization=12)
    resto = b""
    leido = 0
    while limite is None or leido < limite:
        b = f.read(32 << 20)
        if not b:
            break
        leido += len(b)
        progreso[0] = leido
        b = resto + b
        k = b.rfind(b"\n")
        resto = b[k + 1 :]
        cupo.acquire()
        yield b[:k]
    if resto.strip() and limite is None:
        cupo.acquire()
        yield resto


def fuente_volcado(ruta):
    """URL de dumps.wikimedia.org del volcado, sacada de su nombre
    (wikidata-AAAAMMDD-all.json.bz2); None si el nombre no la dice."""
    b = os.path.basename(ruta)
    m = re.fullmatch(r"wikidata-(\d{8})-all\.json\.bz2", b)
    if not m:
        return None
    return f"https://dumps.wikimedia.org/wikidatawiki/entities/{m[1]}/{b}"


def sha256(ruta):
    h = hashlib.sha256()
    with open(ruta, "rb") as f:
        for b in iter(lambda: f.read(1 << 24), b""):
            h.update(b)
    return h.hexdigest()


def main():
    ruta, salida = sys.argv[1], sys.argv[2]
    limite = (
        float(sys.argv[sys.argv.index("--gb") + 1]) * 1e9
        if "--gb" in sys.argv
        else None
    )
    os.makedirs(salida, exist_ok=True)
    nombres = ("etiquetas.tsv.gz", "parentesco.tsv.gz", "personas.jsonl.gz")
    fs = [
        gzip.open(
            os.path.join(salida, n), "wt", encoding="utf-8", compresslevel=1
        )
        for n in nombres
    ]
    fs[0].write("qid\tetiqueta\tdescripcion_es\n")
    fs[1].write("qid\tpropiedad\tqid_destino\ttipo\trango\n")
    cupo = threading.BoundedSemaphore(40)
    progreso = [0]
    cuentas = [0, 0, 0, 0]
    t0 = time.time()
    ultimo = 0
    with mp.Pool(14) as pool:
        for n, *txt in pool.imap_unordered(
            trozo, bloques(ruta, limite, cupo, progreso)
        ):
            cupo.release()
            cuentas[0] += n
            for i, t in enumerate(txt):
                if t:
                    fs[i].write(t)
                    cuentas[i + 1] += t.count("\n")
            if progreso[0] - ultimo > 20e9:
                ultimo = progreso[0]
                s = time.time() - t0
                print(
                    f"{progreso[0] / 1e9:.0f} GB · {s / 60:.0f} min · "
                    f"{progreso[0] / 1e6 / s:.0f} MB/s · "
                    f"{cuentas[0]:,} elementos · {cuentas[3]:,} personas · "
                    f"{cuentas[2]:,} parentescos",
                    flush=True,
                )
    for f in fs:
        f.close()
    manifiesto = {
        "fuente": fuente_volcado(ruta),
        "volcado": os.path.basename(ruta),
        "completo": limite is None,
        "descomprimido_bytes": progreso[0],
        "elementos": cuentas[0],
        "etiquetas": cuentas[1],
        "parentescos": cuentas[2],
        "personas": cuentas[3],
        "minutos": round((time.time() - t0) / 60, 1),
        "sha256": {n: sha256(os.path.join(salida, n)) for n in nombres},
    }
    with open(
        os.path.join(salida, "manifiesto.json"), "w", encoding="utf-8"
    ) as f:
        json.dump(manifiesto, f, ensure_ascii=False, indent=2)
    print(json.dumps(manifiesto, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    main()
