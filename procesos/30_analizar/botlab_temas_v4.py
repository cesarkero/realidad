#!/usr/bin/env python3
"""SOCIAL-LAB · temas de los vídeos v4 (regla:temas-v2, asistente:claude, sin
verificar).

Etapas (con .venv/bin/python):  embeber | muestra | validar [umbral] | asignar
[umbral] | agrupar Palabras clave (modelo/botlab/temas.csv, como R/botlab.R) con
prioridad; si no casan, embeddings multilingual-e5-base: el título (centrado,
restando la media de los títulos sin tema) se compara con el PROTOTIPO de cada
tema (media de los títulos que ya casan por palabras; con menos de 8, se suma la
`consulta`). Coseno >= umbral -> ese tema; si no, «otro». (El coseno directo
título-consulta se probó y no sirve: precisión 14-22 %, los títulos son muy
cortos.) Salida: data/botlab/temas/video_tema.tsv  (video_id, tema, similitud,
metodo). Lee la base en RO. No usa API."""

import csv, os, re, sys, json, sqlite3, unicodedata, collections
import numpy as np

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
DB = os.path.join(RAIZ, "data/realidad.sqlite")
OUT = os.path.join(RAIZ, "data/botlab/temas")
TEMAS = os.path.join(RAIZ, "modelo/botlab/temas.csv")
# fijado con data/botlab/temas/muestra_revisada.tsv (ver plan_botlab)
UMBRAL = 0.30
# temas de la v3 (las 25 primeras filas); los demás son los añadidos en la v4
NORIG = 25


def plano(s):
    s = "".join(
        c
        for c in unicodedata.normalize("NFD", s.lower())
        if not unicodedata.combining(c)
    )
    return re.sub(r"[^a-z ]+", " ", s).strip()


def temas():
    with open(TEMAS, encoding="utf8") as f:
        return list(csv.DictReader(f))


def videos():
    c = sqlite3.connect("file:%s?mode=ro" % DB, uri=True)
    return c, c.execute("SELECT id, titulo FROM yt_video").fetchall()


def palabras(tm, titulo):
    t = plano(titulo or "")
    for r in tm:
        if re.search(r"(^| )(%s)( |$)" % r["palabras"], t):
            return r["id"]
    return None


def embed(textos):
    import torch
    from transformers import AutoTokenizer, AutoModel

    dev = "cuda" if torch.cuda.is_available() else "cpu"
    M = "intfloat/multilingual-e5-base"
    tk = AutoTokenizer.from_pretrained(M, local_files_only=True)
    mod = AutoModel.from_pretrained(M, local_files_only=True).eval()
    if dev == "cuda":
        mod = mod.half().to(dev)
    out = []
    for j in range(0, len(textos), 128):
        b = tk(
            ["query: " + t for t in textos[j : j + 128]],
            padding=True,
            truncation=True,
            max_length=96,
            return_tensors="pt",
        ).to(dev)
        with torch.no_grad():
            o = mod(**b).last_hidden_state
        k = b["attention_mask"].unsqueeze(-1)
        out.append(
            torch.nn.functional.normalize((o * k).sum(1) / k.sum(1), dim=1)
            .float()
            .cpu()
            .numpy()
        )
    return np.vstack(out)


def prototipos(tm, vs, E, Cons):
    ids = [r["id"] for r in tm]
    pal = [palabras(tm, v[1]) for v in vs]
    sin = [i for i, p in enumerate(pal) if not p]
    Ec = E - E[sin].mean(0)
    Ec = Ec / np.linalg.norm(Ec, axis=1, keepdims=True)
    mu = E[sin].mean(0)
    Cc = Cons - mu
    Cc = Cc / np.linalg.norm(Cc, axis=1, keepdims=True)
    P = np.zeros((len(ids), E.shape[1]))
    for t, i_d in enumerate(ids):
        m = [i for i, p in enumerate(pal) if p == i_d]
        P[t] = Ec[m].sum(0) if m else 0
        if len(m) < 8:
            P[t] += Cc[t] * (8 - len(m)) / 2
    P /= np.linalg.norm(P, axis=1, keepdims=True)
    return ids, pal, Ec @ P.T


def clasificar(um):
    tm = temas()
    c, vs = videos()
    E = np.load(os.path.join(OUT, "emb_titulos.npy"))
    Cons = np.load(os.path.join(OUT, "emb_temas.npy"))
    ids, pal, S = prototipos(tm, vs, E, Cons)
    fil = []
    for i, (vid, tit) in enumerate(vs):
        o = int(S[i].argmax())
        if pal[i]:
            fil.append((vid, pal[i], S[i][ids.index(pal[i])], "palabras"))
        elif S[i][o] >= um:
            fil.append((vid, ids[o], S[i][o], "embeddings"))
        else:
            fil.append((vid, "otro", S[i][o], "embeddings"))
    return tm, c, vs, fil


def validar(um):
    tm, c, vs, fil = clasificar(um)
    pred = {r[0]: r for r in fil}
    tp = fp = fn = tot = 0
    for r in csv.DictReader(
        open(os.path.join(OUT, "muestra_revisada.tsv"), encoding="utf8"),
        delimiter="\t",
    ):
        acept = r["tema_aceptado"].split("|")
        p = pred[r["video_id"]]
        # la muestra se sacó de los títulos sin palabras de la v3; los
        # que ya casan con las nuevas no cuentan
        if p[3] == "palabras":
            continue
        tot += 1
        if p[1] != "otro":
            if p[1] in acept:
                tp += 1
            else:
                fp += 1
        elif acept != ["otro"] and "otro" not in acept:
            fn += 1
    print(
        "umbral %.2f: muestra %d · asignados %d · aciertos %d · precisión "
        "%.0f %% · sin asignar pero con tema %d"
        % (um, tot, tp + fp, tp, 100 * tp / max(1, tp + fp), fn)
    )


def medir(c, fil, tm):
    orig = {r["id"] for r in tm[:NORIG]}
    n = len(fil)
    ant = {r[0] for r in fil if r[3] == "palabras" and r[1] in orig}
    pal = {r[0] for r in fil if r[3] == "palabras"}
    des = {r[0] for r in fil if r[1] != "otro"}
    print(
        "vídeos con tema: antes (25 temas, palabras) %d (%.1f %%) · "
        "palabras con los 31 temas %d (%.1f %%) · después %d (%.1f %%) "
        "de %d"
        % (
            len(ant),
            100 * len(ant) / n,
            len(pal),
            100 * len(pal) / n,
            len(des),
            100 * len(des) / n,
            n,
        )
    )
    tema = {r[0]: r[1] for r in fil}
    cnt = collections.Counter()
    cnt_a = collections.Counter()
    tot = set()
    for vid, aut in c.execute(
        "SELECT video_id, autor_yt FROM yt_comentario WHERE desaparecido_en "
        "IS NULL AND autor_yt IS NOT NULL AND texto IS NOT NULL"
    ):
        tot.add(aut)
        if vid in des:
            cnt[aut] += 1
        if vid in ant:
            cnt_a[aut] += 1
    for nom, cc in (("antes", cnt_a), ("después", cnt)):
        k = sum(1 for v in cc.values() if v >= 5)
        print(
            "cuentas con >=5 mensajes en vídeos con tema, %s: %d de %d "
            "(%.1f %%)" % (nom, k, len(tot), 100 * k / len(tot))
        )
    print("reparto:", collections.Counter(r[1] for r in fil).most_common())


def main():
    e = sys.argv[1]
    os.makedirs(OUT, exist_ok=True)
    um = float(sys.argv[2]) if len(sys.argv) > 2 else UMBRAL
    if e == "embeber":
        tm = temas()
        c, vs = videos()
        np.save(
            os.path.join(OUT, "emb_titulos.npy"),
            embed([v[1] or "." for v in vs]),
        )
        np.save(
            os.path.join(OUT, "emb_temas.npy"),
            embed([r["consulta"] for r in tm]),
        )
    elif e == "muestra":
        tm = temas()
        c, vs = videos()
        E = np.load(os.path.join(OUT, "emb_titulos.npy"))
        rng = np.random.default_rng(7)
        cand = [i for i, v in enumerate(vs) if not palabras(tm[:NORIG], v[1])]
        print(
            "(la muestra revisada ya existe; esto solo la regenera, sin las "
            "etiquetas)"
        )
    elif e == "validar":
        for u in [um] if len(sys.argv) > 2 else (0.15, 0.20, 0.25, 0.30, 0.35):
            validar(u)
    elif e == "asignar":
        tm, c, vs, fil = clasificar(um)
        with open(
            os.path.join(OUT, "video_tema.tsv"), "w", encoding="utf8"
        ) as f:
            f.write("video_id\ttema\tsimilitud\tmetodo\n")
            for r in fil:
                f.write("%s\t%s\t%.4f\t%s\n" % r)
        medir(c, fil, tm)


main()
