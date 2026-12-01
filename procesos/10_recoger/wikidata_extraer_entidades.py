"""Segunda pasada sobre el volcado de Wikidata: lo que no son personas.

La primera pasada (`wikidata_extraer.py`) guarda personas, parentescos y
etiquetas. Esta guarda, en entidades.jsonl.gz, los elementos que el proyecto
cita y que no son humanos:

- `ref`: los que nombran las personas extraídas como partido (P102), empleador
(P108), miembro de (P463), cargo (P39), estudios (P69), afiliación (P1416)
u organización dirigida (P2389);
- `espana`: los que tienen P17 o P495 España y alguna web o red (P856, P2397,
P2002, P12361), para los canales de medios y organizaciones;
- `red`: los de las clases de `modelo/red/clases.csv` con el mínimo de
Wikipedias de esa clase;
- `medio`: los de las clases de `modelo/medios/clases_wikidata.csv`;
- `obra`: las obras (P50 o P170) de las personas que ya están en la base
(`fuentes/WIKIDATA/qids_base.txt`).

Además, de todos los humanos:
- humanos.tsv.gz: número de Wikipedias (sitelinks) y sexo (P21);
- parentesco_ref.tsv.gz: cada declaración de parentesco con su identificador,
su tipo (P1039), su rango y sus referencias («afirmado en» P248 y URL P854),
una fila por referencia (o una sin referencia);
- ficha.tsv.gz: de las personas de personas.jsonl.gz, cada declaración de
foto, nacimiento, muerte, web y perfiles, empleador, ocupación y estudios
con su identificador, inicio (P580), fin (P582) y número de referencias.

Uso: python -I procesos/10_recoger/wikidata_extraer_entidades.py <volcado>
<extracto> [--gb N]"""

import csv
import gzip
import json
import multiprocessing as mp
import os
import re
import sys
import threading
import time

import indexed_bzip2

sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
# noqa: E402
from wikidata_extraer import (
    ESPANA,
    IDIOMAS,
    ENLACES,
    PARENTESCO,
    _declaraciones,
    _ids,
    _valor,
    bloques,
    fuente_volcado,
    sha256,
)

REDES = ("P856", "P2397", "P2002", "P12361")
PROPS_REF = ("P102", "P108", "P463", "P39", "P69", "P1416", "P2389")
RE_ID = re.compile(r'"id":"(Q\d+)"')
REF = set()
RED = {}
MEDIO = set()
AUTORES = set()
CLASES = set()
PERSONAS = set()
FICHA = (
    "P18",
    "P569",
    "P570",
    "P856",
    "P6634",
    "P2002",
    "P2013",
    "P2003",
    "P12361",
    "P4033",
    "P2397",
    "P108",
    "P106",
    "P69",
)


def _limpio(v):
    return str(v).replace("\t", " ").replace("\n", " ") if v is not None else ""


def _parentescos(qid, cl):
    out = []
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
            refs = []
            for r in c.get("references", ()):
                af = [_valor(s) for s in r["snaks"].get("P248", ())]
                url = [_valor(s) for s in r["snaks"].get("P854", ())]
                if af or url:
                    refs.append(
                        (
                            r.get("hash", ""),
                            af[0] if af else "",
                            url[0] if url else "",
                        )
                    )
            for h, af, url in refs or [("", "", "")]:
                out.append(
                    f"{qid}\t{c['id']}\t{p}\t{v}\t{tipo}\t{c.get('rank', '')}\t{h}\t{_limpio(af)}\t{_limpio(url)}\n"
                )
    return out


def _ficha(qid, cl):
    out = []
    for p in FICHA:
        for c in cl.get(p, ()):
            if c.get("rank") == "deprecated":
                continue
            v = _valor(c["mainsnak"])
            if v is None:
                continue
            qu = c.get("qualifiers", {})
            ini = next((_valor(s) for s in qu.get("P580", ())), None)
            fin = next((_valor(s) for s in qu.get("P582", ())), None)
            out.append(
                f"{qid}\t{p}\t{c['id']}\t{_limpio(v)}\t{_limpio(ini)}\t{_limpio(fin)}\t"
                f"{len(c.get('references', ()))}\t{c.get('rank', '')}\n"
            )
    return out


def trozo(datos):
    ent, sl, par, fi = [], [], [], []
    for linea in datos.decode("utf-8").split("\n"):
        linea = linea.rstrip(",")
        if len(linea) < 3:
            continue
        ids = set(RE_ID.findall(linea))
        if not ids:
            continue
        j = linea.find('"id":"')
        qid = linea[j + 6 : linea.find('"', j + 6)]
        humano = "Q5" in ids
        candidato = (
            qid in REF or (ids & ESPANA) or (ids & CLASES) or (ids & AUTORES)
        )
        if not (humano or candidato):
            continue
        x = json.loads(linea)
        cl = x.get("claims", {})
        p31 = _ids(cl, "P31")
        n_sl = len(x.get("sitelinks", {}))
        if "Q5" in p31:
            sexo = next(iter(_ids(cl, "P21") - {None}), "")
            sl.append(f"{qid}\t{n_sl}\t{sexo}\n")
            par.extend(_parentescos(qid, cl))
            if qid in PERSONAS:
                fi.extend(_ficha(qid, cl))
            continue
        motivos = []
        if qid in REF:
            motivos.append("ref")
        if (_ids(cl, "P17") | _ids(cl, "P495")) & ESPANA and any(
            p in cl for p in REDES
        ):
            motivos.append("espana")
        if any(n_sl >= RED[c] for c in p31 & RED.keys()):
            motivos.append("red")
        if p31 & MEDIO:
            motivos.append("medio")
        if (_ids(cl, "P50") | _ids(cl, "P170")) & AUTORES:
            motivos.append("obra")
        if not motivos:
            continue
        s = x.get("sitelinks", {})
        ent.append(
            json.dumps(
                {
                    "id": qid,
                    "motivos": motivos,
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
                    "sitelinks": n_sl,
                    "enlaces": {k: s[k]["title"] for k in ENLACES if k in s},
                    "declaraciones": _declaraciones(cl),
                },
                ensure_ascii=False,
            )
            + "\n"
        )
    return "".join(ent), "".join(sl), "".join(par), "".join(fi)


def cargar(extracto):
    with gzip.open(
        os.path.join(extracto, "personas.jsonl.gz"), "rt", encoding="utf-8"
    ) as f:
        for linea in f:
            x = json.loads(linea)
            PERSONAS.add(x["id"])
            d = x["declaraciones"]
            for p in PROPS_REF:
                for v in d.get(p, ()):
                    if isinstance(v["v"], str) and v["v"].startswith("Q"):
                        REF.add(v["v"])
    with open("modelo/red/clases.csv", encoding="utf-8") as f:
        for r in csv.DictReader(f):
            if r["qid_tipo"] != "Q5":
                RED[r["qid_tipo"]] = min(
                    RED.get(r["qid_tipo"], 10**6), int(r["min_sitelinks"])
                )
    with open("modelo/medios/clases_wikidata.csv", encoding="utf-8") as f:
        MEDIO.update(r["qid"] for r in csv.DictReader(f))
    with open("fuentes/WIKIDATA/qids_base.txt", encoding="utf-8") as f:
        AUTORES.update(l.strip() for l in f if l.strip())
    CLASES.update(RED.keys() | MEDIO)


def main():
    ruta, salida = sys.argv[1], sys.argv[2]
    limite = (
        float(sys.argv[sys.argv.index("--gb") + 1]) * 1e9
        if "--gb" in sys.argv
        else None
    )
    cargar(salida if limite is None else "fuentes/WIKIDATA/extracto")
    print(
        f"ref {len(REF):,} · clases red {len(RED)} · medio {len(MEDIO)} · "
        f"autores {len(AUTORES):,}",
        flush=True,
    )
    os.makedirs(salida, exist_ok=True)
    nombres = (
        "entidades.jsonl.gz",
        "humanos.tsv.gz",
        "parentesco_ref.tsv.gz",
        "ficha.tsv.gz",
    )
    fs = [
        gzip.open(
            os.path.join(salida, n), "wt", encoding="utf-8", compresslevel=1
        )
        for n in nombres
    ]
    fs[1].write("qid\tsitelinks\tsexo\n")
    fs[2].write(
        "qid\tst\tpropiedad\tqid_destino\ttipo\trango\tref\tafirmado_en\turl\n"
    )
    fs[3].write("qid\tprop\tst\tvalor\tdesde\thasta\treferencias\trango\n")
    cupo = threading.BoundedSemaphore(40)
    progreso = [0]
    cuentas = [0, 0, 0, 0]
    t0 = time.time()
    ultimo = 0
    with mp.Pool(14) as pool:
        for txt in pool.imap_unordered(
            trozo, bloques(ruta, limite, cupo, progreso)
        ):
            cupo.release()
            for i, t in enumerate(txt):
                if t:
                    fs[i].write(t)
                    cuentas[i] += t.count("\n")
            if progreso[0] - ultimo > 50e9:
                ultimo = progreso[0]
                s = time.time() - t0
                print(
                    f"{progreso[0] / 1e9:.0f} GB · {s / 60:.0f} min · "
                    f"{progreso[0] / 1e6 / s:.0f} MB/s · "
                    f"{cuentas[0]:,} entidades · {cuentas[1]:,} humanos · "
                    f"{cuentas[2]:,} parentescos",
                    flush=True,
                )
    for f in fs:
        f.close()
    m = os.path.join(salida, "manifiesto_entidades.json")
    manifiesto = {
        "fuente": fuente_volcado(ruta),
        "completo": limite is None,
        "descomprimido_bytes": progreso[0],
        "entidades": cuentas[0],
        "humanos": cuentas[1],
        "parentesco_ref": cuentas[2],
        "ficha": cuentas[3],
        "minutos": round((time.time() - t0) / 60, 1),
        "sha256": {n: sha256(os.path.join(salida, n)) for n in nombres},
    }
    with open(m, "w", encoding="utf-8") as f:
        json.dump(manifiesto, f, ensure_ascii=False, indent=2)
    print(json.dumps(manifiesto, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    main()
