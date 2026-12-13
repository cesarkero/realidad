"""Candidatas por promesa, en local (2026-12-12): reutiliza e5 + bge-reranker
de promesas_emparejar_local.py. Por promesa: top 5 BOE, top 5 Consejo de
Ministros (en el periodo de Gobierno) + 2 de cada uno fuera del periodo
(marcados), y top 3 de iniciativas del Congreso (XV) con su resultado.
Solo lectura. Uso: .venv/bin/python -I \
procesos/30_analizar/promesas_candidatas_local.py --ref <referencia.csv> \
--salida <candidatas.json>
"""

import argparse
import csv
import importlib.util
import json
import re
import sqlite3
from pathlib import Path

import torch

D0, D1 = "2023-11-17", "2026-10-06"  # Gobierno: toma y cese
AMPLIO = ("2023-01-01", "2026-12-12")  # para los marcados «fuera»
spec = importlib.util.spec_from_file_location(
    "pel", "procesos/30_analizar/promesas_emparejar_local.py"
)
pel = importlib.util.module_from_spec(spec)
spec.loader.exec_module(pel)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--ref", required=True)
    ap.add_argument("--salida", required=True)
    ap.add_argument(
        "--apartados", help="json de moncloa_apartados.py: texto completo CM"
    )
    ap.add_argument(
        "--sinonimos",
        help="csv patron,expansion: se añade a la consulta (no al texto)",
    )
    ap.add_argument(
        "--seccion3",
        action="store_true",
        help="añade al BOE las Órdenes y Reales Decretos de la sección III "
        "estatales (ayudas, programas, bases): la sección I no los trae",
    )
    a = ap.parse_args()
    sin = (
        list(csv.DictReader(Path(a.sinonimos).read_text("utf-8").splitlines()))
        if a.sinonimos
        else []
    )
    con = sqlite3.connect("file:data/realidad.sqlite?mode=ro", uri=True)
    cor = pel.corpus(con, True)
    if a.seccion3:
        cor += [
            ("BOE", i, f, t)
            for i, f, t in con.execute(
                "SELECT identificador, fecha, titulo FROM boe_disposicion "
                "WHERE seccion LIKE 'III%' AND departamento NOT LIKE "
                "'COMUNI%' AND (titulo LIKE 'Orden %' OR titulo LIKE "
                "'Real Decreto %')"
            )
        ]
    cor = [c for c in cor if AMPLIO[0] <= c[2] <= AMPLIO[1]]
    ini = con.execute(
        "SELECT num_expediente, fecha_presentacion, tipo || ': ' || objeto, "
        "resultado FROM iniciativa_legislativa"
    ).fetchall()
    if a.apartados:
        cor += [
            ("CM", "CM", d, f"{h}. {b}"[:700])
            for d, h, b in json.loads(Path(a.apartados).read_text("utf-8"))
        ]
    rows = list(csv.DictReader(Path(a.ref).read_text("utf-8").splitlines()))
    te = pel.AutoTokenizer.from_pretrained("intfloat/multilingual-e5-base")
    me = pel.AutoModel.from_pretrained("intfloat/multilingual-e5-base")
    me = me.half().cuda().eval()
    tr = pel.AutoTokenizer.from_pretrained("BAAI/bge-reranker-v2-m3")
    mr = (
        pel.AutoModelForSequenceClassification.from_pretrained(
            "BAAI/bge-reranker-v2-m3"
        )
        .half()
        .cuda()
        .eval()
    )
    E = pel.emb(te, me, [c[3] for c in cor], "passage: ")
    EI = pel.emb(te, me, [i[2] for i in ini], "passage: ")

    def rer(q, textos, idx, k):
        p = tr(
            [q] * len(idx),
            [textos[i] for i in idx],
            padding=True,
            truncation=True,
            max_length=256,
            return_tensors="pt",
        ).to("cuda")
        with torch.no_grad():
            s = mr(**p).logits.view(-1).float().tolist()
        return [i for _, i in sorted(zip(s, idx), reverse=True)[:k]]

    def top(qe, M, ok, q, textos, k):
        ix = [i for i in range(len(ok)) if ok[i]]
        s = (M[ix] @ qe[0]).float()
        c = [ix[i] for i in s.topk(min(30, len(ix))).indices.tolist()]
        return rer(q, textos, c, k)

    tx = [c[3] for c in cor]
    txi = [i[2] for i in ini]
    dentro = [D0 <= c[2] <= D1 for c in cor]
    fuera = [not d for d in dentro]
    res = {}
    for r in rows:
        q = r["frase"]
        for x in sin:  # el patrón es de R (PCRE): (?i) vale también en re
            if re.search(x["patron"], q):
                q += " " + x["expansion"]
        qe = pel.emb(te, me, [q], "query: ")
        out = []
        for src in ("BOE", "CM"):
            for ok, k in ((dentro, 5), (fuera, 2)):
                m = [o and c[0] == src for o, c in zip(ok, cor)]
                for i in top(qe, E, m, q, tx, k):
                    c = cor[i]
                    out.append(
                        {
                            "src": src,
                            "ref": c[1] if src == "BOE" else "CM:" + c[2],
                            "fecha": c[2],
                            "texto": c[3][:300],
                            "estado": "",
                            "fuera": ok is fuera,
                        }
                    )
        for i in top(qe, EI, [True] * len(ini), q, txi, 3):
            n, f, t, e = ini[i]
            out.append(
                {
                    "src": "CONGRESO",
                    "ref": n,
                    "fecha": f,
                    "texto": t[:300],
                    "estado": e,
                    "fuera": not (D0 <= f <= D1),
                }
            )
        for j, c in enumerate(out, 1):
            c["id"] = f"{'BMP'[('BOE', 'CM', 'CONGRESO').index(c['src'])]}{j}"
        res[r["id"]] = out
    with Path(a.salida).open("w") as f:
        json.dump(res, f, ensure_ascii=False, indent=1)
    print(len(res), "promesas")


if __name__ == "__main__":
    main()
