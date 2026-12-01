#!/usr/bin/env python3
"""Tono (SOCIESCORE): método local para «hostil / no hostil» por mensaje, medido
frente a las etiquetas de Opus. Autoría de lo que produce: regla:tono-local-v1
(candidato, sin verificar). Etiquetas de referencia: asistente:claude vía API.
Subcomandos:
    evaluar --modelo qwen3:8b --gpu N [--n 0]
        mide P/R/F1 en la muestra m* (ollama local, think off, T=0)
        -> scratch/<modelo>.jsonl
    entrenar
        clasificador en CPU (TF-IDF palabras+caracteres + señal del léxico,
        LR, 5 pliegues)
    peso_cpu
        TODOS los mensajes en CPU -> peso_cpu.tsv (mensaje_id, peso, p_leve,
        p_media, p_grave); lo llama diario.R cada día
    clasificar --gpu N --solo-nuevos [--modelo M] [--limite K]
        escribe data/botlab/tono/local.jsonl (id, hostil, dirigido)
Nada sale a la red salvo ollama en 127.0.0.1. Usa python3 -I."""

import argparse, json, os, sqlite3, sys, time, urllib.request

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
sys.path.insert(0, os.path.join(RAIZ, "procesos", "30_analizar"))
D = os.path.join(RAIZ, "data/botlab/tono")
ETIQ = os.path.join(D, "etiquetas.jsonl")
LOCAL = os.path.join(D, "local.jsonl")
MODELO_DEF = "qwen3:8b"


def sis():
    import importlib.util

    s = importlib.util.spec_from_file_location(
        "api_tono", os.path.join(RAIZ, "procesos/30_analizar/api_tono.py")
    )
    m = importlib.util.module_from_spec(s)
    s.loader.exec_module(m)
    return m


SALIDA_JSON = (
    '\n\nResponde SOLO con JSON: {"hostil": true|false, "tipo": "ninguno"|'
    '"insulto"|"descalificacion"|"burla_desprecio"|'
    '"amenaza_deseo_mal"|"etiqueta_bando"|"comparacion_denigrante"|'
    '"deshumanizacion"}'
)
# gravedad decidida por el usuario (2026-11-16): grave x1,5 / media x1 / leve
# x0,5 / ninguno 0
PESO = {
    "amenaza_deseo_mal": 1.5,
    "deshumanizacion": 1.5,
    "insulto": 1.0,
    "descalificacion": 1.0,
    "comparacion_denigrante": 1.0,
    "burla_desprecio": 0.5,
    "etiqueta_bando": 0.5,
    "ninguno": 0.0,
}


def peso(h, t):
    return (PESO.get(t, 1.0) or 1.0) if h else 0.0


def ollama(puerto, modelo, sistema, usuario):
    cuerpo = {
        "model": modelo,
        "stream": False,
        "think": False,
        "format": "json",
        "keep_alive": "30m",
        "options": {"temperature": 0, "num_ctx": 2048, "num_predict": 60},
        "messages": [
            {"role": "system", "content": sistema},
            {"role": "user", "content": usuario},
        ],
    }
    r = urllib.request.Request(
        f"http://127.0.0.1:{puerto}/api/chat",
        json.dumps(cuerpo).encode(),
        {"Content-Type": "application/json"},
    )
    d = json.load(urllib.request.urlopen(r, timeout=300))
    return json.loads(d["message"]["content"])


def servidor(gpu, puerto):
    """Lanza un ollama propio en la GPU indicada (no toca el del sistema ni
    los ASR)."""
    import subprocess

    env = dict(
        os.environ,
        CUDA_VISIBLE_DEVICES=str(gpu),
        OLLAMA_HOST=f"127.0.0.1:{puerto}",
        OLLAMA_NUM_PARALLEL="4",
        OLLAMA_MAX_LOADED_MODELS="1",
        OLLAMA_MODELS="/usr/share/ollama/.ollama/models",
    )
    p = subprocess.Popen(
        ["ollama", "serve"],
        env=env,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    for _ in range(60):
        try:
            urllib.request.urlopen(
                f"http://127.0.0.1:{puerto}/api/tags", timeout=2
            )
            return p
        except Exception:
            time.sleep(1)
    p.kill()
    sys.exit("ollama no arrancó")


def prm(a):
    return a.sistema, None


def clasificar_lote(puerto, modelo, items, hilos=4):
    from concurrent.futures import ThreadPoolExecutor

    api = sis()
    sistema = api.SIS + SALIDA_JSON

    def uno(it):
        try:
            r = ollama(puerto, modelo, sistema, api.texto(it))
            h = bool(r.get("hostil"))
            t = str(r.get("tipo", "insulto")) if h else "ninguno"
            return it["id"], h, t
        except Exception as e:
            return it["id"], None, "error:" + str(e)[:60]

    with ThreadPoolExecutor(hilos) as ex:
        yield from ex.map(uno, items)


def metricas(y, p):
    tp = sum(1 for a, b in zip(y, p) if a and b)
    fp = sum(1 for a, b in zip(y, p) if not a and b)
    fn = sum(1 for a, b in zip(y, p) if a and not b)
    P = tp / max(tp + fp, 1)
    R = tp / max(tp + fn, 1)
    return dict(
        P=round(P, 3),
        R=round(R, 3),
        F1=round(2 * P * R / max(P + R, 1e-9), 3),
        tp=tp,
        fp=fp,
        fn=fn,
        n=len(y),
    )


def evaluar(a):
    items = [json.loads(l) for l in open(ETIQ, encoding="utf8")]
    if a.n:
        items = [i for i in items if i["id"][0] == "m"][: a.n] + [
            i for i in items if i["id"][0] == "c"
        ]
    p = servidor(a.gpu, 11500 + a.gpu)
    try:
        t0 = time.time()
        res = list(clasificar_lote(11500 + a.gpu, a.modelo, items, a.hilos))
        dt = time.time() - t0
    finally:
        p.terminate()
    out = os.path.join(a.salida, a.modelo.replace(":", "_") + ".jsonl")
    pred = {i: (h, d) for i, h, d in res}
    with open(out, "w") as f:
        for i, h, d in res:
            f.write(json.dumps(dict(id=i, hostil=h, tipo=d)) + "\n")
    err = sum(1 for _, h, _ in res if h is None)
    for pref in "mc":
        s = [
            i
            for i in items
            if i["id"][0] == pref and pred[i["id"]][0] is not None
        ]
        print(
            pref,
            metricas([i["hostil"] for i in s], [pred[i["id"]][0] for i in s]),
        )
    print(
        f"{a.modelo}: {dt:.0f} s, {dt / len(items):.3f} s/mensaje "
        f"(hilos={a.hilos}), errores={err} -> {out}"
    )


CLASES = ["ninguno", "leve", "media", "grave"]


def clase(h, t):
    return (
        "ninguno"
        if not h
        else {1.5: "grave", 1.0: "media", 0.5: "leve"}[peso(h, t)]
    )


def entrenar(a):
    """Clasificador de gravedad (4 clases) en CPU, 5 pliegues. Guarda
    probabilidades por mensaje en clasificador_cv.json."""
    import numpy as np, scipy.sparse as sp, csv
    from sklearn.feature_extraction.text import TfidfVectorizer
    from sklearn.linear_model import LogisticRegression
    from sklearn.model_selection import StratifiedKFold

    items = [json.loads(l) for l in open(ETIQ, encoding="utf8")]
    lex = {r["id"]: r for r in csv.DictReader(open(a.lexico))}
    y = np.array([CLASES.index(clase(i["hostil"], i["tipo"])) for i in items])
    tx = [i["texto"] for i in items]
    L = sp.csr_matrix(
        np.array(
            [
                [
                    float(lex[i["id"]][k] == "TRUE")
                    for k in ("lex", "desc", "ataq", "amen", "etiq", "emo")
                ]
                for i in items
            ]
        )
        * 2
    )
    pr = np.zeros((len(items), 4))
    for tr, te in StratifiedKFold(5, shuffle=True, random_state=1).split(tx, y):
        vw = TfidfVectorizer(
            ngram_range=(1, 2),
            min_df=2,
            sublinear_tf=True,
            strip_accents="unicode",
        )
        vc = TfidfVectorizer(
            analyzer="char_wb",
            ngram_range=(2, 5),
            min_df=3,
            sublinear_tf=True,
            max_features=60000,
        )
        t_tr = [tx[i] for i in tr]
        vw.fit(t_tr)
        vc.fit(t_tr)
        X = lambda ix: sp.hstack(
            [
                vw.transform([tx[i] for i in ix]),
                vc.transform([tx[i] for i in ix]),
                L[ix],
            ]
        ).tocsr()
        lr = LogisticRegression(
            C=a.C, max_iter=3000, class_weight="balanced"
        ).fit(X(tr), y[tr])
        pr[np.ix_(te, lr.classes_)] = lr.predict_proba(X(te))
    json.dump(
        {i["id"]: [float(v) for v in p] for i, p in zip(items, pr)},
        open(os.path.join(a.salida, "clasificador_cv.json"), "w"),
    )
    print("guardado clasificador_cv.json (probabilidades de", CLASES, ")")


def peso_cpu(a):
    """Clasifica TODOS los mensajes (CPU) y escribe
    data/botlab/tono/peso_cpu.tsv: mensaje_id, peso esperado (0-1,5) y
    probabilidades por clase. Entrena con las etiquetas de Opus
    (etiquetas.jsonl y, si existe, etiquetas_graves.jsonl). Tope y fórmula
    de Tono: ver notas/plan_botlab.md (2026-11-16): tono = 100*max(0, 1 -
    sum(peso)/(n+10)/0,50)."""
    import numpy as np, pandas as pd, scipy.sparse as sp, subprocess, tempfile
    from sklearn.feature_extraction.text import TfidfVectorizer
    from sklearn.linear_model import LogisticRegression

    K = ["lex", "desc", "ataq", "amen", "etiq", "emo"]
    flags = a.flags or os.path.join(
        tempfile.mkdtemp(prefix="tono_"), "flags.csv"
    )
    if not a.flags:
        subprocess.run(
            [
                "Rscript",
                os.path.join(RAIZ, "procesos/30_analizar/tono_lexico_flags.R"),
                flags,
            ],
            cwd=RAIZ,
            check=True,
        )
    fl = pd.read_csv(flags).set_index("id")
    items = []
    for f in (ETIQ, os.path.join(D, "etiquetas_graves.jsonl")):
        if os.path.exists(f):
            items += [json.loads(l) for l in open(f, encoding="utf8")]
    items = [i for i in items if i.get("msg") in fl.index]
    y = np.array([CLASES.index(clase(i["hostil"], i["tipo"])) for i in items])
    tx = [i["texto"] for i in items]
    Lm = lambda ids: sp.csr_matrix(fl.loc[ids, K].astype(float).values * 2)
    vw = TfidfVectorizer(
        ngram_range=(1, 2), min_df=2, sublinear_tf=True, strip_accents="unicode"
    ).fit(tx)
    vc = TfidfVectorizer(
        analyzer="char_wb",
        ngram_range=(2, 5),
        min_df=3,
        sublinear_tf=True,
        max_features=60000,
    ).fit(tx)
    X = lambda t, ids: sp.hstack(
        [vw.transform(t), vc.transform(t), Lm(ids)]
    ).tocsr()
    lr = LogisticRegression(C=5, max_iter=3000, class_weight="balanced").fit(
        X(tx, [i["msg"] for i in items]), y
    )
    c = sqlite3.connect(
        "file:" + os.path.join(RAIZ, "data/realidad.sqlite") + "?mode=ro",
        uri=True,
        timeout=120,
    )
    ids, tt = [], []
    for i, t in c.execute(
        "SELECT id, texto FROM yt_comentario WHERE desaparecido_en IS NULL "
        "AND texto IS NOT NULL AND length(trim(texto))>=3"
    ):
        if i in fl.index:
            ids.append(i)
            tt.append(t[:2000])
    # X (mismas claves que R/botlab.R: mensaje = publicacion.uri_red)
    for i, t in c.execute(
        "SELECT p.uri_red, p.texto FROM publicacion p JOIN perfil_red r ON "
        "r.red = 'x' AND r.usuario = p.autor_red WHERE p.red = 'x' AND "
        "p.texto IS NOT NULL AND length(trim(p.texto)) >= 3"
    ):
        if i in fl.index:
            ids.append(i)
            tt.append(t[:2000])
    w = np.array([0, 0.5, 1, 1.5])
    tmp = a.salida + ".tmp"
    with open(tmp, "w", encoding="utf8") as f:
        f.write("mensaje_id\tpeso\tp_leve\tp_media\tp_grave\n")
        for k in range(0, len(ids), 20000):
            P = np.zeros((len(ids[k : k + 20000]), 4))
            P[:, lr.classes_] = lr.predict_proba(
                X(tt[k : k + 20000], ids[k : k + 20000])
            )
            for i, p in zip(ids[k : k + 20000], P):
                f.write(
                    f"{i}\t{p @ w:.4f}\t{p[1]:.4f}\t{p[2]:.4f}\t{p[3]:.4f}\n"
                )
    os.replace(tmp, a.salida)
    print(
        f"{len(ids)} mensajes -> {a.salida} (entrenado con {len(items)} "
        "etiquetas)"
    )


def candidatos(a):
    """Pasa qwen3 (GPU) por los k mensajes sin etiquetar de mayor P(grave)
    -> qwen_candidatos.jsonl (para procesos/30_analizar/api_tono.py muestra
    --dirigida)."""
    import csv

    hechos = set()
    for f in (ETIQ, os.path.join(D, "etiquetas_graves.jsonl")):
        if os.path.exists(f):
            hechos |= {json.loads(l)["msg"] for l in open(f, encoding="utf8")}
    pc = sorted(
        (
            (float(r["p_grave"]), r["mensaje_id"])
            for r in csv.DictReader(
                open(os.path.join(D, "peso_cpu.tsv")), delimiter="\t"
            )
            if r["mensaje_id"] not in hechos
        ),
        reverse=True,
    )[: a.k]
    c = sqlite3.connect(
        "file:" + os.path.join(RAIZ, "data/realidad.sqlite") + "?mode=ro",
        uri=True,
        timeout=120,
    )
    api = sis()
    items = []
    for _, i in pc:
        r = c.execute(
            "SELECT y.texto, y.padre_id, v.titulo FROM yt_comentario y LEFT "
            "JOIN yt_video v ON v.id = y.video_id WHERE y.id = ?",
            (i,),
        ).fetchone()
        if r:
            items.append(
                dict(
                    id=i,
                    texto=r[0][:2000],
                    titulo=(r[2] or "")[:200],
                    padre=(api._padre(c, r[1]) if r[1] else ""),
                )
            )
    p = servidor(a.gpu, 11500 + a.gpu)
    try:
        with open(
            os.path.join(D, "qwen_candidatos.jsonl"), "w", encoding="utf8"
        ) as f:
            for i, h, t in clasificar_lote(
                11500 + a.gpu, a.modelo, items, a.hilos
            ):
                if h is not None:
                    f.write(json.dumps(dict(msg=i, hostil=h, tipo=t)) + "\n")
    finally:
        p.terminate()
    print(len(items), "candidatos evaluados")


def clasificar(a):
    c = sqlite3.connect(
        "file:" + os.path.join(RAIZ, "data/realidad.sqlite") + "?mode=ro",
        uri=True,
        timeout=120,
    )
    hechos = set()
    if a.solo_nuevos and os.path.exists(LOCAL):
        for l in open(LOCAL, encoding="utf8"):
            try:
                hechos.add(json.loads(l)["msg"])
            except Exception:
                pass
    q = (
        "SELECT y.id, y.texto, y.padre_id, v.titulo FROM yt_comentario y "
        "LEFT JOIN yt_video v ON v.id = y.video_id "
        "WHERE y.desaparecido_en IS NULL AND y.texto IS NOT NULL AND "
        "length(trim(y.texto)) >= 3 ORDER BY y.id"
    )
    pend = []
    for r in c.execute(q):
        if r[0] in hechos:
            continue
        pend.append(
            dict(
                id=r[0],
                texto=r[1][:2000],
                titulo=(r[3] or "")[:200],
                padre=(sis()._padre(c, r[2]) if r[2] else ""),
            )
        )
        if a.limite and len(pend) >= a.limite:
            break
    print(
        f"{len(pend)} por clasificar con {a.modelo} en GPU {a.gpu}", flush=True
    )
    p = servidor(a.gpu, 11500 + a.gpu)
    try:
        with open(LOCAL, "a", encoding="utf8") as f:
            for k in range(0, len(pend), 200):
                lote = pend[k : k + 200]
                for i, h, d in clasificar_lote(
                    11500 + a.gpu, a.modelo, lote, a.hilos
                ):
                    if h is None:
                        continue
                    f.write(
                        json.dumps(
                            dict(
                                msg=i,
                                hostil=h,
                                tipo=d,
                                peso=peso(h, d),
                                modelo=a.modelo,
                                autoria="regla:tono-local-v1",
                            )
                        )
                        + "\n"
                    )
                f.flush()
                print(k + len(lote), "/", len(pend), flush=True)
    finally:
        p.terminate()


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    s = ap.add_subparsers(dest="cmd", required=True)
    e = s.add_parser("evaluar")
    e.add_argument("--modelo", default=MODELO_DEF)
    e.add_argument("--gpu", type=int, default=0)
    e.add_argument("--n", type=int, default=0)
    e.add_argument("--hilos", type=int, default=4)
    e.add_argument("--salida", default=D)
    t = s.add_parser("entrenar")
    t.add_argument(
        "--lexico", default=os.path.join(D, "lexico_en_etiquetas.csv")
    )
    t.add_argument("--C", type=float, default=5)
    t.add_argument("--salida", default=D)
    c = s.add_parser("clasificar")
    c.add_argument("--gpu", type=int, default=0)
    c.add_argument("--solo-nuevos", action="store_true")
    c.add_argument("--modelo", default=MODELO_DEF)
    c.add_argument("--hilos", type=int, default=4)
    c.add_argument("--limite", type=int, default=0)
    q = s.add_parser("peso_cpu")
    q.add_argument("--salida", default=os.path.join(D, "peso_cpu.tsv"))
    q.add_argument("--flags", default="")
    q = s.add_parser("candidatos")
    q.add_argument("--gpu", type=int, default=1)
    q.add_argument("--k", type=int, default=2000)
    q.add_argument("--modelo", default=MODELO_DEF)
    q.add_argument("--hilos", type=int, default=4)
    a = ap.parse_args()
    {
        "candidatos": candidatos,
        "evaluar": evaluar,
        "entrenar": entrenar,
        "clasificar": clasificar,
        "peso_cpu": peso_cpu,
    }[a.cmd](a)
