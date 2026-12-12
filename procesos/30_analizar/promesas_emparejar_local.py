"""Piloto 2026-12-12: emparejar promesas con actos por significado, en local.
e5-base (embeddings) + bge-reranker-v2-m3 sobre titulos BOE (seccion I) y
referencias del Consejo de Ministros del periodo de la legislatura.
Solo lectura de la base. Salida: <dir>/local_top.json (top 5 por promesa
y por metodo) y tiempos.
Uso: .venv/bin/python -I procesos/30_analizar/promesas_emparejar_local.py \
  --dir data/promesas/piloto_2026-12-12 [--consultas <json id->texto>]
"""

import argparse
import csv
import glob
import json
import sqlite3
import time

import torch
from transformers import (
    AutoModel,
    AutoModelForSequenceClassification,
    AutoTokenizer,
)

MUESTRA = "data/promesas/muestra_medibilidad_2026-12-11.csv"
EXCL = {
    "nombramiento",
    "condecoracion",
    "toma_razon",
    "gasto_subvencion",
    "tramite",
}
HF = "/home/cesarkero/.cache/huggingface/hub/"


def periodos(con):
    el = sorted(
        con.execute(
            "SELECT legislatura, MIN(fecha_eleccion) FROM programa_electoral "
            "WHERE legislatura NOT LIKE 'PE-%' "
            "GROUP BY 1"
        ).fetchall(),
        key=lambda x: x[1],
    )
    return {
        leg: (d, el[i + 1][1] if i + 1 < len(el) else "9999")
        for i, (leg, d) in enumerate(el)
    }


def corpus(con, estatal=False):
    c = [
        ("BOE", i, f, t)
        for i, f, t in con.execute(
            "SELECT identificador, fecha, titulo FROM boe_disposicion "
            "WHERE seccion LIKE 'I.%'"
            + (
                " AND departamento NOT LIKE 'COMUNIDAD%'"
                " AND departamento NOT LIKE 'COMUNITAT%'"
                if estatal
                else ""
            )
        )
    ]
    for f in sorted(glob.glob("data/referencias_cm_20??_boe.csv")):
        for r in csv.DictReader(open(f, encoding="utf-8")):
            if r["tipo"] not in EXCL:
                c.append(
                    (
                        "CM",
                        r["boe_id"] or "CM",
                        r["fecha"],
                        f"{r['ministerio']}: {r['texto']}",
                    )
                )
    return c


@torch.no_grad()
def emb(tok, mod, textos, pref, bs=256):
    out = []
    for i in range(0, len(textos), bs):
        b = tok(
            [pref + t for t in textos[i : i + bs]],
            padding=True,
            truncation=True,
            max_length=128,
            return_tensors="pt",
        ).to("cuda")
        h = mod(**b).last_hidden_state
        m = b["attention_mask"].unsqueeze(-1)
        v = (h * m).sum(1) / m.sum(1)
        out.append(torch.nn.functional.normalize(v, dim=-1).half())
    return torch.cat(out)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--dir", required=True)
    ap.add_argument("--consultas", help="json id -> texto de busqueda (Haiku)")
    ap.add_argument("--etiqueta", default="local")
    ap.add_argument(
        "--estatal",
        action="store_true",
        help="sin departamento COMUNIDAD*/COMUNITAT* (autonomicos)",
    )
    a = ap.parse_args()
    con = sqlite3.connect("file:data/realidad.sqlite?mode=ro", uri=True)
    per = periodos(con)
    cor = corpus(con, a.estatal)
    fechas = [c[2] for c in cor]
    rows = list(csv.DictReader(open(MUESTRA, encoding="utf-8")))
    cons = json.load(open(a.consultas)) if a.consultas else {}
    t0 = time.time()
    te = AutoTokenizer.from_pretrained("intfloat/multilingual-e5-base")
    me = AutoModel.from_pretrained("intfloat/multilingual-e5-base")
    me = me.half().cuda().eval()
    tr = AutoTokenizer.from_pretrained("BAAI/bge-reranker-v2-m3")
    mr = (
        AutoModelForSequenceClassification.from_pretrained(
            "BAAI/bge-reranker-v2-m3"
        )
        .half()
        .cuda()
        .eval()
    )
    carga = time.time() - t0
    torch.cuda.synchronize()
    t0 = time.time()
    E = emb(te, me, [c[3] for c in cor], "passage: ")
    torch.cuda.synchronize()
    t_corpus = time.time() - t0
    res, t_q = {}, 0.0
    for r in rows:
        q = cons.get(r["id"]) or r["frase"]
        d, h = per[r["legislatura"]]
        idx = [i for i, f in enumerate(fechas) if d <= f < h]
        torch.cuda.synchronize()
        t0 = time.time()
        qe = emb(te, me, [q], "query: ")
        s = (E[idx] @ qe[0]).float()
        top = s.topk(min(30, len(idx))).indices.tolist()
        cand = [idx[i] for i in top]
        pares = tr(
            [q] * len(cand),
            [cor[i][3] for i in cand],
            padding=True,
            truncation=True,
            max_length=256,
            return_tensors="pt",
        ).to("cuda")
        with torch.no_grad():
            rs = mr(**pares).logits.view(-1).float().tolist()
        torch.cuda.synchronize()
        t_q += time.time() - t0
        fmt = lambda i: {
            "src": cor[i][0],
            "id": cor[i][1],
            "fecha": cor[i][2],
            "texto": cor[i][3][:230],
        }
        res[r["id"]] = {
            "emb": [fmt(i) for i in cand[:5]],
            "rerank": [
                fmt(i) for _, i in sorted(zip(rs, cand), reverse=True)[:5]
            ],
        }
    import os

    os.makedirs(a.dir, exist_ok=True)
    tiempos = {
        "corpus_n": len(cor),
        "carga_s": carga,
        "corpus_embed_s": t_corpus,
        "consultas_s": t_q,
        "por_promesa_s": t_q / len(rows),
    }
    json.dump(
        {"tiempos": tiempos, "res": res},
        open(f"{a.dir}/{a.etiqueta}_top.json", "w"),
        ensure_ascii=False,
        indent=1,
    )
    print(tiempos)


if __name__ == "__main__":
    main()
