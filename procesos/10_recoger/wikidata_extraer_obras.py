"""Tercera pasada sobre el volcado de Wikidata: obras de autores españoles.

Guarda en obras.tsv.gz una fila por obra y autor (P50 autor, P170 creador)
cuando el autor es una persona con nacionalidad española del extracto
(personas.jsonl.gz con P27 España). Así las personas que reciban QID más
adelante tienen su obra sin volver a descargar el volcado.

Columnas: obra, autor, prop, titulo_es, titulo_mul, titulo (P1476), titulo_en,
fecha (P577), tipo (P31, primero), editorial (P123), isbn13, isbn10, doi.

Uso: python -I procesos/10_recoger/wikidata_extraer_obras.py <volcado>
<extracto> [--gb N]"""

import gzip
import json
import multiprocessing as mp
import os
import re
import sys
import threading
import time

sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
from wikidata_extraer import (  # noqa: E402
    ESPANA,
    _ids,
    _valor,
    bloques,
    fuente_volcado,
    sha256,
)

RE_ID = re.compile(r'"id":"(Q\d+)"')
AUTORES = set()


def _primero(cl, p):
    for c in cl.get(p, ()):
        if c.get("rank") != "deprecated":
            v = _valor(c["mainsnak"])
            if v is not None:
                return str(v).replace("\t", " ").replace("\n", " ")
    return ""


def trozo(datos):
    out = []
    for linea in datos.decode("utf-8").split("\n"):
        linea = linea.rstrip(",")
        if len(linea) < 3 or ('"P50"' not in linea and '"P170"' not in linea):
            continue
        if not set(RE_ID.findall(linea)) & AUTORES:
            continue
        x = json.loads(linea)
        cl = x.get("claims", {})
        lab = x.get("labels", {})
        t = [
            (lab.get(k) or {})
            .get("value", "")
            .replace("\t", " ")
            .replace("\n", " ")
            for k in ("es", "mul")
        ]
        ten = (
            (lab.get("en") or {})
            .get("value", "")
            .replace("\t", " ")
            .replace("\n", " ")
        )
        resto = [
            _primero(cl, "P1476"),
            ten,
            _primero(cl, "P577"),
            _primero(cl, "P31"),
            _primero(cl, "P123"),
            _primero(cl, "P212"),
            _primero(cl, "P957"),
            _primero(cl, "P356"),
        ]
        for p in ("P50", "P170"):
            for a in _ids(cl, p) & AUTORES:
                out.append("\t".join([x["id"], a, p] + t + resto) + "\n")
    return "".join(out)


def main():
    ruta, salida = sys.argv[1], sys.argv[2]
    limite = (
        float(sys.argv[sys.argv.index("--gb") + 1]) * 1e9
        if "--gb" in sys.argv
        else None
    )
    with gzip.open(
        os.path.join("fuentes/WIKIDATA/extracto", "personas.jsonl.gz"),
        "rt",
        encoding="utf-8",
    ) as f:
        for linea in f:
            x = json.loads(linea)
            if {c["v"] for c in x["declaraciones"].get("P27", ())} & ESPANA:
                AUTORES.add(x["id"])
    print(f"autores {len(AUTORES):,}", flush=True)
    os.makedirs(salida, exist_ok=True)
    nombre = "obras.tsv.gz"
    fo = gzip.open(
        os.path.join(salida, nombre), "wt", encoding="utf-8", compresslevel=1
    )
    fo.write(
        "obra\tautor\tprop\ttitulo_es\ttitulo_mul\ttitulo\ttitulo_en\tfecha\ttipo\teditorial\tisbn13\tisbn10\tdoi\n"
    )
    cupo = threading.BoundedSemaphore(40)
    progreso = [0]
    n = 0
    t0 = time.time()
    ultimo = 0
    with mp.Pool(14) as pool:
        for txt in pool.imap_unordered(
            trozo, bloques(ruta, limite, cupo, progreso)
        ):
            cupo.release()
            if txt:
                fo.write(txt)
                n += txt.count("\n")
            if progreso[0] - ultimo > 100e9:
                ultimo = progreso[0]
                s = time.time() - t0
                print(
                    f"{progreso[0] / 1e9:.0f} GB · {s / 60:.0f} min · {n:,} "
                    "filas",
                    flush=True,
                )
    fo.close()
    m = {
        "fuente": fuente_volcado(ruta),
        "completo": limite is None,
        "autores": len(AUTORES),
        "filas": n,
        "minutos": round((time.time() - t0) / 60, 1),
        "sha256": {nombre: sha256(os.path.join(salida, nombre))},
    }
    with open(
        os.path.join(salida, "manifiesto_obras.json"), "w", encoding="utf-8"
    ) as f:
        json.dump(m, f, ensure_ascii=False, indent=2)
    print(json.dumps(m, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    main()
