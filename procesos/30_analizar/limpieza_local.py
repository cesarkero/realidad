"""Limpieza destilada de las etiquetas pagadas (2026-11-13, usuario;
asistente:claude, sin verificar).

Descarta (estado 'descartada', no se publica) las afirmaciones PENDIENTES de
tipo «dato» (≤ 70 palabras, sin contraste ni verificación) que el clasificador
local da por improbablemente comprobables. El clasificador (TF-IDF 1-2 gramas +
regresión logística) se entrena con las ~57.000 etiquetas de la pasada completa
de Sonnet (data/api/clasificar_cache.jsonl, sin API) y las del usuario/Fable
(etiquetas_locales.jsonl). Local, sin red, sin gasto.

Uso (desde la raíz): .venv/bin/python -I procesos/30_analizar/limpieza_local.py
    (sin opción)    en seco: mide (validación cruzada) y cuenta qué se
                    descartaría
    --aplicar       copia previa + UPDATE en transacciones cortas (lo llama
                    diario.R)
    --deshacer      devuelve a pendiente lo descartado por esta regla (desde la
                    copia)
    --perdida 0.01  pérdida máxima de comprobables (Sonnet) que fija el umbral
                    (defecto 1 %)

Protección: lo que la API etiquetó como comprobable NO se descarta aunque el
clasificador lo puntúe bajo (usa la etiqueta, mejor que el modelo). Para lo
etiquetado se puntúa con la predicción fuera de pliegue (honesta); para lo no
etiquetado, con el modelo completo."""

import argparse, csv, collections, datetime, hashlib, json, os, re, sqlite3, sys

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
os.chdir(RAIZ)
DB = "data/realidad.sqlite"
CACHE = "data/api/clasificar_cache.jsonl"
ITEMS = "data/api/clasificar_2026-11-10/corpus"
LOCALES = "data/api/clasificar_2026-11-10/etiquetas_locales.jsonl"
# una copia por ejecución (clasificador_AAAAMMDD_HHMMSS.csv), nunca se
# sobrescribe
COPIA_DIR = "data/api/clasificador_copias"
# ids ya evaluados: el modo diario solo mira los nuevos
EVALUADAS = "data/api/clasificador_evaluadas.txt"
# fijado el 2026-11-13 con CV (pierde 1,00 % de comprobables de Sonnet);
# --medir lo recalcula
UMBRAL = 0.098
INFORME = "data/api/clasificador_local_20261113.json"
AUTOR = "regla:clasificador-local-v1"


def nws(t):
    return re.sub(r"\s+", " ", t).strip().lower()


def clave(t):
    return hashlib.md5(nws(t).encode()).hexdigest()[:16]


def etiquetados():
    """{clave: (texto, comprobable 0/1)}: normales de la caché + etiquetas
    locales (usuario/Fable) de textos que no están en la caché."""
    por = {}
    for f in sorted(os.listdir(ITEMS)):
        if f.startswith("normales_") and f.endswith(".items.json"):
            for it in json.load(open(f"{ITEMS}/{f}", encoding="utf-8")):
                por[it["clave"]] = it["literal"]
    out = {}
    for l in open(CACHE, encoding="utf-8"):
        r = json.loads(l)
        if r["tramo"] == "normales" and r["clave"] in por:
            out[clave(por[r["clave"]])] = (
                por[r["clave"]],
                int(r["res"]["comprobable_final"] == "si"),
            )
    for l in open(LOCALES, encoding="utf-8"):
        r = json.loads(l)
        out.setdefault(
            clave(r["texto"]), (r["texto"], int(bool(r["comprobable"])))
        )
    return out


def rasgos(ts):
    import numpy as np

    return np.array(
        [
            [
                len(t.split()) / 70,
                bool(re.search(r"%|por ciento", t)),
                bool(re.search(r"millon|mil\b|\d\.\d{3}", t)),
                bool(re.search(r"\b(yo|mi|me)\b", t, re.I)),
                "?" in t,
            ]
            for t in ts
        ],
        float,
    )


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--aplicar", action="store_true")
    ap.add_argument("--deshacer", action="store_true")
    ap.add_argument("--perdida", type=float, default=0.01)
    ap.add_argument(
        "--medir",
        action="store_true",
        help="validación cruzada y umbral nuevo (~2 min); sin ella usa "
        "UMBRAL fijo y tarda poco",
    )
    ap.add_argument(
        "--todas", action="store_true", help="evalúa también lo ya evaluado"
    )
    a = ap.parse_args()
    if a.deshacer:
        return deshacer()
    import numpy as np
    from scipy.sparse import hstack, csr_matrix
    from sklearn.feature_extraction.text import TfidfVectorizer
    from sklearn.linear_model import LogisticRegression
    from sklearn.metrics import roc_auc_score
    from sklearn.model_selection import StratifiedKFold, cross_val_predict

    E = etiquetados()
    ks = list(E)
    X = [E[k][0] for k in ks]
    y = np.array([E[k][1] for k in ks])
    v = TfidfVectorizer(ngram_range=(1, 2), min_df=2, sublinear_tf=True)
    A = hstack([v.fit_transform(X), csr_matrix(rasgos(X))]).tocsr()
    lr = LogisticRegression(C=3, max_iter=3000, class_weight="balanced")
    if a.medir:
        oof = cross_val_predict(
            lr,
            A,
            y,
            cv=StratifiedKFold(5, shuffle=True, random_state=1),
            method="predict_proba",
        )[:, 1]
        auc = roc_auc_score(y, oof)
        # umbral: el mayor con pérdida de comprobables ≤ --perdida (sobre las
        # etiquetas, fuera de pliegue)
        pos = np.sort(oof[y == 1])
        q = float(pos[int(len(pos) * a.perdida)])
        low = oof < q
        print(
            f"{len(y):,} textos etiquetados ({int(y.sum()):,} comprobables) "
            f"· AUC {auc:.3f} · umbral {q:.3f}: fuera {low.mean():.1%},"
            " "
            f"comprobables perdidos {int(y[low].sum())} "
            f"({y[low].sum() / y.sum():.2%})"
        )
    else:
        oof = None
        q = UMBRAL
        auc = None
        low = np.zeros(len(y), bool)
    lr.fit(A, y)
    idx = {k: i for i, k in enumerate(ks)}
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    # 2026-11-23 (usuario, propuesta 20261122-234010-375081): no se aplica a
    # debates, mítines ni ruedas de prensa (en una muestra de 20, ~10 eran
    # comprobables)
    cand = con.execute("""SELECT a.id, a.literal, a.estado, a.nota_contraste
                           FROM afirmacion a
        LEFT JOIN transcripcion t
        ON t.id = substr(a.origen_id, 1, instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = t.fuente_id
        WHERE a.origen_tipo = 'transcripcion' AND a.tipo = 'dato'
        AND a.estado = 'pendiente' AND a.contrastado_por IS NULL
        AND a.verificado_por IS NULL
          AND COALESCE(p.tipo_pieza, '') NOT IN ('debate', 'mitin',
          'rueda_prensa')""").fetchall()
    cand = [c for c in cand if len(c[1].split()) <= 70]
    ev = (
        set(open(EVALUADAS, encoding="utf-8").read().split())
        if os.path.exists(EVALUADAS)
        else None
    )
    # primera vez: lo que hay ya lo evaluó la pasada del 2026-11-13; solo
    # se siembra
    if ev is None and not a.todas:
        if a.aplicar:
            open(EVALUADAS, "w").write("\n".join(c[0] for c in cand) + "\n")
            print(
                f"sembrada la marca con {len(cand):,} afirmaciones ya evaluadas"
            )
        return
    if not a.todas:
        cand = [c for c in cand if c[0] not in ev]
    # protección: lo que una persona dio por comprobable en la revisión al azar
    # nunca se descarta
    humanas = set()
    rr = "data/api/revision_azar/respuestas.jsonl"
    if os.path.exists(rr):
        for l in open(rr, encoding="utf-8"):
            try:
                d = json.loads(l)
                if d.get("veredicto") == "si":
                    humanas.add(d["id"])
            except Exception:
                pass
    cand = [c for c in cand if c[0] not in humanas]
    evaluadas_ahora = [c[0] for c in cand]
    nue = [c for c in cand if clave(c[1]) not in idx]
    pn = (
        lr.predict_proba(
            hstack(
                [
                    v.transform([c[1] for c in nue]),
                    csr_matrix(rasgos([c[1] for c in nue])),
                ]
            ).tocsr()
        )[:, 1]
        if nue
        else []
    )
    pnue = {c[0]: p for c, p in zip(nue, pn)}
    sel, cnt = [], collections.Counter()
    for i, lit, est, nota in cand:
        k = clave(lit)
        if k in idx:
            j = idx[k]
            if y[j] == 1:
                cnt["etiquetada comprobable: se conserva"] += 1
                continue
            p, ori = (
                (
                    oof[j]
                    if oof is not None
                    else float(lr.predict_proba(A[j])[0, 1])
                ),
                "etiquetada",
            )
        else:
            p, ori = pnue[i], "sin etiqueta"
        if p < q:
            sel.append((i, p, ori, nota))
            cnt[ori] += 1
    print(
        f"pendientes de tipo dato ≤ 70 palabras: {len(cand):,} (etiquetadas "
        f"{len(cand) - len(nue):,}, sin etiqueta {len(nue):,}) → se "
        f"descartan {len(sel):,}: {dict(cnt)}"
    )
    if a.medir:
        json.dump(
            {
                "fecha": datetime.date.today().isoformat(),
                "textos": len(y),
                "comprobables": int(y.sum()),
                "auc": round(auc, 4),
                "umbral": round(q, 4),
                "perdida_max": a.perdida,
                "fuera_etiquetas": round(float(low.mean()), 4),
                "perdidos": int(y[low].sum()),
                "pendientes_candidatas": len(cand),
                "descartadas": len(sel),
                "detalle": dict(cnt),
            },
            open(INFORME, "w"),
            indent=1,
        )
    if not a.aplicar:
        print("(en seco; --aplicar para escribir)")
        return
    os.makedirs(COPIA_DIR, exist_ok=True)
    COPIA = (
        f"{COPIA_DIR}/clasificador_{datetime.datetime.now():%Y%m%d_%H%M%S}.csv"
    )
    with open(COPIA, "w", encoding="utf-8", newline="") as f:
        w = csv.writer(f)
        w.writerow(["id", "estado", "contrastado_por", "nota_contraste"])
        for i, p, ori, nota in sel:
            w.writerow([i, "pendiente", "", nota or ""])
    c = sqlite3.connect(DB, timeout=120)
    c.execute("PRAGMA busy_timeout = 120000")
    hoy = datetime.datetime.now().isoformat(timespec="seconds")
    n = 0
    # transacciones cortas (la cola escribe en la misma base)
    for lo in range(0, len(sel), 300):
        with c:
            for i, p, ori, nota in sel[lo : lo + 300]:
                n += c.execute(
                    "UPDATE afirmacion SET estado = 'descartada', "
                    "contrastado_por = ?, nota_contraste = ? WHERE id = "
                    "? AND estado = 'pendiente' AND contrastado_por IS "
                    "NULL",
                    (
                        AUTOR,
                        f"Limpieza: clasificador local (p = {p:.2f} < "
                        f"{q:.2f}, {ori}) · {AUTOR} · {hoy[:10]}",
                        i,
                    ),
                ).rowcount
    with open(EVALUADAS, "a") as f:
        f.write("\n".join(evaluadas_ahora) + "\n")
    print(
        f"{n:,} afirmaciones → 'descartada' ({AUTOR}) de {len(cand):,} "
        f"nuevas; copia en {COPIA}"
    )


def deshacer():
    c = sqlite3.connect(DB, timeout=120)
    c.execute("PRAGMA busy_timeout = 120000")
    n = 0
    import glob

    filas = [
        r
        for f in sorted(glob.glob(COPIA_DIR + "/*.csv"))
        + ["data/api/copia_clasificador_20261113.csv"]
        if os.path.exists(f)
        for r in csv.DictReader(open(f, encoding="utf-8"))
    ]
    for lo in range(0, len(filas), 300):
        with c:
            for r in filas[lo : lo + 300]:
                n += c.execute(
                    "UPDATE afirmacion SET estado = 'pendiente', "
                    "contrastado_por = NULL, nota_contraste = ? WHERE "
                    "id = ? AND estado = 'descartada' AND "
                    "contrastado_por = ?",
                    (r["nota_contraste"] or None, r["id"], AUTOR),
                ).rowcount
    print(f"{n:,} afirmaciones vuelven a 'pendiente'")


if __name__ == "__main__":
    try:
        main()
    except Exception as e:  # código ≠ 0 si algo falla (diario.R lo ve)
        print("limpieza_local FALLÓ:", repr(e), file=sys.stderr)
        sys.exit(1)
