#!/usr/bin/env python3
"""Postura hacia la entidad citada (SOCIAL-LAB, análisis de citas) con la API de
Anthropic, por lotes (Batch API, -50 %).

Para qué: etiquetar una muestra de menciones (apoyo · neutro · crítica · hostil
HACIA la entidad citada) con la que entrenar y medir un clasificador local
(decisión del usuario, 2026-11-16, notas/plan_botlab.md). No clasifica las
~101.000 menciones: eso lo hará el modelo local con estas etiquetas. Lo que sale
es asistente:claude (API), sin verificar.

Pasos (siempre con procesos/90_mantener/api_lanzar.sh, que pone la clave;
nunca leer .env):
    muestra --n 1000   elige menciones al azar (YouTube y X, sin homónimos) +
                       los 3 casos del usuario + gold_150
    estimar            coste previsto, sin red (api_lanzar.sh
                       procesos/30_analizar/api_postura.py estimar --estimar)
    lanzar --tope USD  crea el lote si el coste máximo posible cabe en el tope
    recoger            descarga resultados, escribe etiquetas y mide frente a
                       los casos de prueba
Salidas en data/botlab/postura/: api_muestra.jsonl y, por modelo,
api_lote_<m>.json, api_etiquetas_<m>.jsonl, api_informe_<m>.json"""

import argparse, collections, json, os, random, sqlite3, sys, time

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
SALIDA = os.path.join(RAIZ, "data/botlab/postura")
MUESTRA = os.path.join(SALIDA, "api_muestra.jsonl")
SUFIJO = ""


def ruta(base, modelo, ext):
    return os.path.join(
        SALIDA, f"{base}{SUFIJO}_{modelo.replace('claude-', '')}.{ext}"
    )


MODELO = "claude-opus-5-5"
# $/M entrada, salida (tarifa normal)
PRECIO = {"claude-opus-5-5": (4.0, 20.0), "claude-haiku-5-5": (0.10, 0.50)}
LOTE_DESCUENTO = 0.5
MAX_TOKENS = 800
# tokens de salida medidos en el lote del 16-11 (esfuerzo bajo, JSON corto)
SALIDA_TIPICA = 60
CATS = ["apoyo", "neutro", "critica", "hostil"]

SIS = """Clasificas la POSTURA de un comentario público de YouTube o X hacia \
UNA entidad concreta (la persona, partido o institución citada), no el tono \
general del comentario.

Categorías (siempre hacia la entidad indicada):
- apoyo: la defiende, elogia, felicita o respalda.
- neutro: la menciona sin tomar postura hacia ella: informa, pregunta, la cita \
en una lista o de pasada, o el comentario trata de otra cosa.
- critica: desacuerdo, reproche, acusación o ironía hacia la entidad SIN \
insulto ni descalificación personal.
- hostil: insulto, descalificación, mote despectivo, deseo de mal o ataque \
personal dirigido a la entidad.

Reglas:
1. Un insulto o ataque dirigido a OTRA persona (otro comentarista, otro \
político) no cuenta contra la entidad. Si el comentario es hostil con otro y \
no toma postura hacia la entidad, es neutro.
2. El sarcasmo cuenta por lo que quiere decir: una felicitación irónica a la \
entidad, o celebrar un castigo a la entidad, es critica u hostil, no apoyo.
3. Criticar con dureza una gestión sin insultar es critica, no hostil.
4. Usar un mote despectivo para nombrar a la entidad ya es hostil.
5. Si dudas entre neutro y critica porque la postura no se ve en el texto, \
elige neutro.

Devuelve la postura y un motivo de una línea (máximo 15 palabras)."""

ESQ = {
    "type": "object",
    "additionalProperties": False,
    "required": ["postura", "motivo"],
    "properties": {
        "postura": {"type": "string", "enum": CATS},
        "motivo": {"type": "string"},
    },
}


def db():
    return sqlite3.connect(
        "file:" + os.path.join(RAIZ, "data/realidad.sqlite") + "?mode=ro",
        uri=True,
        timeout=120,
    )


def entes():
    idx = json.load(
        open(
            os.path.join(RAIZ, "web/datos/botlab/menciones/indice.json"),
            encoding="utf8",
        )
    )
    return {r[0]: (r[1], r[7] or "") for r in idx["entes"]}


def texto_usuario(it):
    ent = it["ent"] + (f" ({it['cargo']})" if it.get("cargo") else "")
    como = f"\nAparece como: «{it['clave']}»" if it.get("clave") else ""
    return f"Entidad: {ent}{como}\n\nComentario:\n{it['texto']}"


def casos_usuario():
    """Casos señalados por el usuario (16, 21 y 29 de octubre): comentarios
    públicos de particulares con su postura esperada. Viven fuera del código
    y de git (2026-11-16, usuario); antes los leía botlab_postura.py
    (archivado)."""
    f = os.path.join(SALIDA, "casos_usuario.json")
    return json.load(open(f, encoding="utf8")) if os.path.exists(f) else []


def muestra(a):
    import pandas as pd

    CASOS = casos_usuario()
    random.seed(a.semilla)
    m = pd.read_parquet(
        os.path.join(RAIZ, "data/botlab/menciones/menciones_ab.parquet")
    )
    m = m[m.f.isin(["yt", "x"]) & (m.flag != "homonimo")]
    gold = json.load(
        open(os.path.join(SALIDA, "gold_150.json"), encoding="utf8")
    )
    fuera = {g["msg"] for g in gold if g.get("msg")}
    m = m[~m.msg.isin(fuera)]
    E = entes()
    m = m[m.ent.isin(E)]
    # una mención por mensaje (si cita a varios, una al azar) para no
    # sobrerrepresentar mensajes largos
    m = m.sample(frac=1, random_state=a.semilla).drop_duplicates("msg")
    c = db()
    out = []
    for r in m.itertuples():
        if len(out) >= a.n:
            break
        q = (
            "SELECT texto FROM yt_comentario WHERE id=?"
            if r.f == "yt"
            else "SELECT texto FROM publicacion WHERE red='x' AND id=?"
        )
        t = c.execute(q, (r.msg,)).fetchone()
        if not t or not t[0] or len(t[0]) < 15:
            continue
        nom, cargo = E[r.ent]
        out.append(
            dict(
                id=f"m{len(out):05d}",
                tipo="muestra",
                msg=r.msg,
                red=r.f,
                ent_id=r.ent,
                ent=nom,
                cargo=cargo,
                clave=r.clave,
                via=r.via,
                texto=t[0][:2500],
            )
        )
    for k, cs in enumerate(CASOS):
        out.append(
            dict(
                id=f"u{k}",
                tipo="caso_usuario",
                ent=cs["ent"],
                texto=cs["texto"],
                gold=cs["gold"],
                fuente=cs["fuente"],
            )
        )
    for k, g in enumerate(gold):
        out.append(
            dict(
                id=f"g{k:03d}",
                tipo="gold_asistente",
                msg=g.get("msg"),
                ent=g["ent"],
                clave=g.get("clave"),
                texto=g["texto"][:2500],
                gold=g["gold"],
            )
        )
    with open(MUESTRA, "w", encoding="utf8") as f:
        for o in out:
            f.write(json.dumps(o, ensure_ascii=False) + "\n")
    print(
        f"Muestra: {sum(o['tipo'] == 'muestra' for o in out)} menciones + "
        f"{len(CASOS)} casos del usuario + {len(gold)} gold → {MUESTRA}"
    )
    print(
        "Por red:",
        dict(
            collections.Counter(
                o.get("red") for o in out if o["tipo"] == "muestra"
            )
        ),
    )


def cargar():
    return [json.loads(l) for l in open(MUESTRA, encoding="utf8")]


def muestra_entes(a):
    """Hasta --por menciones al azar de cada una de las --top entidades más
    citadas en YouTube y X (sin homónimos ni los mensajes ya etiquetados),
    para estimar el reparto de postura de cada entidad con su margen
    (2026-11-16, usuario)."""
    import pandas as pd

    m = pd.read_parquet(
        os.path.join(RAIZ, "data/botlab/menciones/menciones_ab.parquet")
    )
    m = m[m.f.isin(["yt", "x"]) & (m.flag != "homonimo")]
    E = entes()
    m = m[m.ent.isin(E)]
    ya = {
        json.loads(l).get("msg")
        for l in open(
            os.path.join(SALIDA, "api_muestra.jsonl"), encoding="utf8"
        )
    }
    top = (
        m.drop_duplicates(["msg", "ent"])
        .ent.value_counts()
        .head(a.top)
        .index.tolist()
    )
    c = db()
    out = []
    for e in top:
        g = (
            m[(m.ent == e) & ~m.msg.isin(ya)]
            .drop_duplicates("msg")
            .sample(frac=1, random_state=a.semilla)
        )
        n = 0
        for r in g.itertuples():
            if n >= a.por:
                break
            q = (
                "SELECT texto FROM yt_comentario WHERE id=?"
                if r.f == "yt"
                else "SELECT texto FROM publicacion WHERE red='x' AND id=?"
            )
            t = c.execute(q, (r.msg,)).fetchone()
            if not t or not t[0] or len(t[0]) < 15:
                continue
            nom, cargo = E[e]
            out.append(
                dict(
                    id=f"e{len(out):06d}",
                    tipo="muestra_ente",
                    msg=r.msg,
                    red=r.f,
                    ent_id=e,
                    ent=nom,
                    cargo=cargo,
                    clave=r.clave,
                    via=r.via,
                    texto=t[0][:2500],
                    universo=int((m.ent == e).sum()),
                )
            )
            n += 1
    with open(
        os.path.join(SALIDA, "api_muestra_entes.jsonl"), "w", encoding="utf8"
    ) as f:
        for o in out:
            f.write(json.dumps(o, ensure_ascii=False) + "\n")
    print(
        f"Muestra por entidad: {len(out)} menciones de {len(top)} entidades "
        "→ api_muestra_entes.jsonl"
    )


def coste(items, modelo):
    """Coste previsto (salida típica 250 tokens con pensamiento a esfuerzo
    bajo) y máximo (MAX_TOKENS de salida)."""
    pin, pout = PRECIO[modelo]
    t_sis = len(SIS) / 3.2
    t_in = sum(len(texto_usuario(i)) / 3.2 + t_sis + 40 for i in items)
    k = LOTE_DESCUENTO / 1e6
    return dict(
        n=len(items),
        tokens_entrada=int(t_in),
        previsto=round(k * (t_in * pin + len(items) * SALIDA_TIPICA * pout), 2),
        maximo=round(k * (t_in * pin + len(items) * MAX_TOKENS * pout), 2),
    )


def peticion(it, modelo):
    return {
        "custom_id": it["id"],
        "params": {
            "model": modelo,
            "max_tokens": MAX_TOKENS,
            "system": [
                {
                    "type": "text",
                    "text": SIS,
                    "cache_control": {"type": "ephemeral"},
                }
            ],
            "messages": [{"role": "user", "content": texto_usuario(it)}],
            "output_config": {
                "effort": "low",
                "format": {"type": "json_schema", "schema": ESQ},
            },
        },
    }


def lanzar(a):
    import anthropic

    LOTE = ruta("api_lote", a.modelo, "json")
    if os.path.exists(LOTE) and not a.otra_vez:
        sys.exit(f"Ya hay un lote en {LOTE}; usa recoger (o --otra-vez)")
    items = cargar()
    c = coste(items, a.modelo)
    print("Coste:", c)
    # tope frente al previsto con margen del 30 % (la salida es un JSON corto:
    # 1.153 peticiones costaron 1,20 USD el 16-11); el «máximo» (todas las
    # respuestas hasta MAX_TOKENS) es teórico y se informa, no bloquea
    # (2026-11-16, usuario aprueba ~10 USD)
    if c["previsto"] * 1.3 > a.tope:
        sys.exit(
            f"El coste previsto con margen ({round(c['previsto'] * 1.3, 2)} "
            f"USD) supera el tope ({a.tope} USD): no se lanza"
        )
    print(
        f"Máximo teórico si todas las respuestas llegaran a {MAX_TOKENS} "
        f"tokens: {c['maximo']} USD"
    )
    client = anthropic.Anthropic(max_retries=6)
    lote = client.messages.batches.create(
        requests=[peticion(i, a.modelo) for i in items]
    )
    json.dump(
        dict(
            id=lote.id,
            modelo=a.modelo,
            n=len(items),
            creado=time.strftime("%Y-%m-%dT%H:%M:%S"),
            coste=c,
            tope=a.tope,
        ),
        open(LOTE, "w", encoding="utf8"),
        indent=1,
    )
    print(f"Lote {lote.id}: {lote.processing_status} · {len(items)} peticiones")


def informe(res, titulo):
    if not res:
        return {}
    ok = sum(r["pred"] == r["gold"] for r in res)
    d = {"n": len(res), "acierto": round(ok / len(res), 3), "por_categoria": {}}
    print(f"{titulo}: acierto {ok}/{len(res)} = {ok / len(res):.0%}")
    for cat in CATS:
        g = [r for r in res if r["gold"] == cat]
        p = [r for r in res if r["pred"] == cat]
        tp = sum(r["pred"] == cat for r in g)
        d["por_categoria"][cat] = dict(
            n=len(g),
            recall=round(tp / len(g), 3) if g else None,
            precision=round(tp / len(p), 3) if p else None,
        )
        print(
            f"  {cat:8s} n={len(g):3d} recall={tp / len(g):.0%}"
            if g
            else f"  {cat:8s} n=0",
            f"precisión={tp / len(p):.0%}" if p else "precisión=–",
        )
    return d


def recoger(a):
    import anthropic

    info = json.load(open(ruta("api_lote", a.modelo, "json"), encoding="utf8"))
    client = anthropic.Anthropic(max_retries=6)
    while True:
        b = client.messages.batches.retrieve(info["id"])
        if b.processing_status == "ended":
            break
        if not a.esperar:
            sys.exit(
                f"Lote {info['id']}: {b.processing_status} · {b.request_counts}"
            )
        time.sleep(60)
    items = {i["id"]: i for i in cargar()}
    PIN, POUT = PRECIO[info["modelo"]]
    gasto, malos, res = 0.0, collections.Counter(), []
    with open(
        ruta("api_etiquetas", a.modelo, "jsonl"), "w", encoding="utf8"
    ) as f:
        for r in client.messages.batches.results(info["id"]):
            it = items[r.custom_id]
            if r.result.type != "succeeded":
                malos[r.result.type] += 1
                continue
            msg = r.result.message
            u = msg.usage
            gasto += (
                LOTE_DESCUENTO
                * (
                    (
                        u.input_tokens
                        + (u.cache_creation_input_tokens or 0) * 1.25
                        + (u.cache_read_input_tokens or 0) * 0.1
                    )
                    * PIN
                    + u.output_tokens * POUT
                )
                / 1e6
            )
            if msg.stop_reason != "end_turn":
                malos[msg.stop_reason] += 1
                continue
            txt = next(
                (bl.text for bl in msg.content if bl.type == "text"), None
            )
            try:
                d = json.loads(txt)
            except Exception:
                malos["json"] += 1
                continue
            o = dict(
                it,
                pred=d["postura"],
                motivo=d["motivo"],
                modelo=info["modelo"],
                autor="asistente:claude (API)",
            )
            f.write(json.dumps(o, ensure_ascii=False) + "\n")
            res.append(o)
    rep = {
        "lote": info["id"],
        "modelo": info["modelo"],
        "gasto_usd": round(gasto, 3),
        "fallos": dict(malos),
        "reparto_muestra": dict(
            collections.Counter(
                o["pred"] for o in res if o["tipo"] == "muestra"
            )
        ),
    }
    print(f"Gasto real: {gasto:.2f} USD · fallos: {dict(malos)}")
    print("Reparto en la muestra:", rep["reparto_muestra"])
    rep["casos_usuario"] = [
        (o["fuente"], o["gold"], o["pred"], o["motivo"])
        for o in res
        if o["tipo"] == "caso_usuario"
    ]
    for x in rep["casos_usuario"]:
        print("  caso usuario:", x)
    rep["frente_gold_asistente"] = informe(
        [o for o in res if o["tipo"] == "gold_asistente"],
        "Frente a gold_150 (etiquetas del asistente, sin verificar)",
    )
    # muestra por entidad: reparto de postura de cada entidad con su margen (IC
    # 95 %, aproximación normal)
    por = collections.defaultdict(list)
    for o in res:
        if o["tipo"] == "muestra_ente":
            por[o["ent_id"]].append(o)
    if por:
        rep["entes"] = {}
        for e, os_ in por.items():
            n = len(os_)
            cuenta = collections.Counter(o["pred"] for o in os_)
            rep["entes"][e] = dict(
                ent=os_[0]["ent"],
                n=n,
                universo=os_[0].get("universo"),
                reparto={c: round(cuenta[c] / n, 3) for c in CATS},
                margen={
                    c: round(
                        1.96
                        * ((cuenta[c] / n) * (1 - cuenta[c] / n) / n) ** 0.5,
                        3,
                    )
                    for c in CATS
                },
            )
        print(f"Entidades con reparto: {len(rep['entes'])}")
    json.dump(
        rep,
        open(ruta("api_informe", a.modelo, "json"), "w", encoding="utf8"),
        ensure_ascii=False,
        indent=1,
    )


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    sp = ap.add_subparsers(dest="cmd", required=True)
    p = sp.add_parser("muestra")
    p.add_argument("--n", type=int, default=1000)
    p.add_argument("--semilla", type=int, default=20261116)
    p = sp.add_parser("muestra_entes")
    p.add_argument("--top", type=int, default=50)
    p.add_argument("--por", type=int, default=200)
    p.add_argument("--semilla", type=int, default=20261116)
    p = sp.add_parser("estimar")
    p.add_argument("--modelo", default=MODELO)
    p.add_argument("--estimar", action="store_true")
    p = sp.add_parser("lanzar")
    p.add_argument("--tope", type=float, required=True)
    p.add_argument("--modelo", default=MODELO)
    p.add_argument("--otra-vez", action="store_true")
    p = sp.add_parser("recoger")
    p.add_argument("--modelo", default=MODELO)
    p.add_argument("--esperar", action="store_true")
    p.add_argument("--tope", type=float, default=0)
    ap.add_argument(
        "--entes",
        action="store_true",
        help="usar api_muestra_entes.jsonl (muestra por entidad)",
    )
    a = ap.parse_args()
    os.makedirs(SALIDA, exist_ok=True)
    if a.entes:
        MUESTRA = os.path.join(SALIDA, "api_muestra_entes.jsonl")
        SUFIJO = "_entes"
    if a.cmd == "muestra":
        muestra(a)
    elif a.cmd == "muestra_entes":
        muestra_entes(a)
    elif a.cmd == "estimar":
        it = cargar()
        for mo in PRECIO:
            print(mo, coste(it, mo))
    elif a.cmd == "lanzar":
        lanzar(a)
    elif a.cmd == "recoger":
        recoger(a)
