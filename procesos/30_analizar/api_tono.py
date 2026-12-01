#!/usr/bin/env python3
"""Tono (SOCIESCORE): etiquetas de referencia «hostil / no hostil» por mensaje
con la API de Anthropic, por lotes (-50 %).

Para qué (2026-11-16, usuario: «medir con la API y clasificar en local de
noche»): el léxico hostil no detecta insultos creativos o con ironía. Estas
etiquetas (asistente:claude, API, sin verificar) sirven para medir el recall y
la precisión del léxico y elegir y ajustar un método local (qwen3 en GPU de
noche o clasificador entrenado) que calcule Tono. No se publica ningún juicio
sobre una cuenta a partir de aquí: es una vara de medir.

Pasos (siempre con procesos/90_mantener/api_lanzar.sh; nunca leer .env):
    muestra --n 1500    mensajes al azar de cuentas con 10 o más mensajes (+
                        los de los perfiles de control de TONO_CONTROL)
    estimar             coste previsto, sin red
    lanzar --tope USD   crea el lote
    recoger [--esperar] descarga y resume
Salidas en data/botlab/tono/ (fuera de git). tono_local.py importa de aquí las
instrucciones (SIS) y el formato del texto (texto(), _padre())."""

import argparse, collections, json, os, random, sqlite3, sys, time

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
SALIDA = os.path.join(RAIZ, "data/botlab/tono")
MUESTRA = os.path.join(SALIDA, "muestra.jsonl")
LOTE = os.path.join(SALIDA, "lote.json")
ETIQ = os.path.join(SALIDA, "etiquetas.jsonl")
MODELO = "claude-opus-5-5"
PRECIO = (4.0, 20.0)
DESCUENTO = 0.5
MAX_TOKENS = 800
SALIDA_TIPICA = 70
# perfiles señalados como mal puntuados: sus mensajes van como casos de control.
# La lista real no se publica; se pasa por entorno, p. ej.
# TONO_CONTROL="Perfil-AAAAA1,Perfil-BBBBB2" (seudónimos inventados de ejemplo).
CONTROL = [
    p.strip()
    for p in os.environ.get("TONO_CONTROL", "").split(",")
    if p.strip()
]

SIS = """Evalúas si un comentario público de YouTube es HOSTIL. Hostil = \
insulta, descalifica, ridiculiza o desprecia a una persona o grupo (sea el \
interlocutor, una persona pública o un colectivo), le desea mal, le amenaza, o \
usa una etiqueta despectiva de bando o una comparación denigrante (p. ej. con \
Goebbels, con enfermedades mentales, con animales).

No es hostil:
- criticar con dureza ideas, decisiones o gestiones sin atacar a la persona;
- la ironía o el humor que no ridiculiza ni desprecia a nadie;
- citar un insulto ajeno para señalarlo o negarlo («me llaman facha», «no soy \
fascista»);
- palabras malsonantes que no van contra nadie («qué mierda de tiempo»).

Ejemplos hostiles: «esa ministra es una psicópata», «tienes el cerebro de una \
ameba», «el discurso es para tontos», «se nota que no te han educado», «no das \
para más», «HDP», «ojalá te pase algo».

Si es hostil, indica el tipo principal y a quién va. Devuelve también un \
motivo de una línea (máximo 15 palabras)."""

ESQ = {
    "type": "object",
    "additionalProperties": False,
    "required": ["hostil", "tipo", "dirigido", "motivo"],
    "properties": {
        "hostil": {"type": "boolean"},
        "tipo": {
            "type": "string",
            "enum": [
                "ninguno",
                "insulto",
                "descalificacion",
                "burla_desprecio",
                "amenaza_deseo_mal",
                "etiqueta_bando",
                "comparacion_denigrante",
                "deshumanizacion",
            ],
        },
        "dirigido": {
            "type": "string",
            "enum": ["nadie", "interlocutor", "persona_publica", "colectivo"],
        },
        "motivo": {"type": "string"},
    },
}


def modo_dirigida():
    """Segunda tanda (graves): salidas propias, sin pisar la primera."""
    global MUESTRA, LOTE, ETIQ
    MUESTRA = os.path.join(SALIDA, "muestra_graves.jsonl")
    LOTE = os.path.join(SALIDA, "lote_graves.json")
    ETIQ = os.path.join(SALIDA, "etiquetas_graves.jsonl")


def muestra_dirigida(a):
    """~n mensajes aún sin etiquetar para enseñar «grave» al clasificador.
    Requiere peso_cpu.tsv y qwen_candidatos.jsonl
    (procesos/30_analizar/tono_local.py peso_cpu / candidatos). Mezcla:
    marcados por qwen3 como amenaza o deshumanización (hasta 40 %), resto de
    mayor P(grave) (hasta 60 %) y 40 % de P(media) alta para separar media
    de grave. Solo texto público."""
    import csv

    pc = {}
    for r in csv.DictReader(
        open(os.path.join(SALIDA, "peso_cpu.tsv"), encoding="utf8"),
        delimiter="\t",
    ):
        pc[r["mensaje_id"]] = (float(r["p_grave"]), float(r["p_media"]))
    hechos = set()
    for f in (
        os.path.join(SALIDA, "etiquetas.jsonl"),
        os.path.join(SALIDA, "etiquetas_graves.jsonl"),
    ):
        if os.path.exists(f):
            hechos |= {json.loads(l)["msg"] for l in open(f, encoding="utf8")}
    qw = {}
    for l in open(
        os.path.join(SALIDA, "qwen_candidatos.jsonl"), encoding="utf8"
    ):
        d = json.loads(l)
        qw[d["msg"]] = d.get("tipo")
    random.seed(a.semilla)
    n_g = int(a.n * 0.6)
    n_q = int(a.n * 0.4)
    A = sorted(
        [
            i
            for i, t in qw.items()
            if t in ("amenaza_deseo_mal", "deshumanizacion")
            and i in pc
            and i not in hechos
        ],
        key=lambda i: -pc[i][0],
    )[:n_q]
    usados = set(A)
    B = [
        i
        for i in sorted(
            (i for i in pc if i not in hechos and i not in usados),
            key=lambda i: -pc[i][0],
        )
    ][: n_g - len(A)]
    usados |= set(B)
    Cn = a.n - len(A) - len(B)
    C = sorted(
        [
            i
            for i in pc
            if i not in hechos and i not in usados and pc[i][0] < 0.15
        ],
        key=lambda i: -pc[i][1],
    )[:3000]
    C = random.sample(C, min(Cn, len(C)))
    cx = db()
    out = []
    for lote, orig in (
        (A, "dirigida_qwen"),
        (B, "dirigida_grave"),
        (C, "dirigida_media"),
    ):
        for i in lote:
            r = cx.execute(
                "SELECT y.texto, y.padre_id, v.titulo FROM yt_comentario y "
                "LEFT JOIN yt_video v ON v.id = y.video_id WHERE y.id = "
                "?",
                (i,),
            ).fetchone()
            if not r or len((r[0] or "").strip()) < 3:
                continue
            out.append(
                dict(
                    id=f"g{len(out):05d}",
                    origen=orig,
                    msg=i,
                    texto=r[0][:2000],
                    titulo=(r[2] or "")[:200],
                    padre=_padre(cx, r[1]),
                    p_grave=round(pc[i][0], 3),
                    p_media=round(pc[i][1], 3),
                )
            )
    with open(MUESTRA, "w", encoding="utf8") as f:
        for o in out:
            f.write(json.dumps(o, ensure_ascii=False) + "\n")
    print(
        f"Muestra dirigida: {collections.Counter(o['origen'] for o in out)} "
        f"→ {MUESTRA}"
    )


def db():
    return sqlite3.connect(
        "file:" + os.path.join(RAIZ, "data/realidad.sqlite") + "?mode=ro",
        uri=True,
        timeout=120,
    )


def muestra(a):
    random.seed(a.semilla)
    c = db()
    autores = [
        r[0]
        for r in c.execute(
            "SELECT autor_yt FROM yt_comentario WHERE desaparecido_en IS "
            "NULL AND texto IS NOT NULL "
            "GROUP BY autor_yt HAVING COUNT(*) >= 10"
        )
    ]
    sel = random.sample(autores, min(len(autores), a.n))
    out = []
    # un mensaje al azar por cuenta: la muestra representa cuentas, no a
    # los que más escriben
    for au in sel:
        r = c.execute(
            "SELECT y.id, y.texto, y.padre_id, v.titulo FROM yt_comentario "
            "y LEFT JOIN yt_video v ON v.id = y.video_id "
            "WHERE y.autor_yt = ? AND y.desaparecido_en IS NULL AND y.texto "
            "IS NOT NULL ORDER BY random() LIMIT 1",
            (au,),
        ).fetchone()
        if not r or len((r[1] or "").strip()) < 3:
            continue
        out.append(
            dict(
                id=f"m{len(out):05d}",
                origen="muestra",
                msg=r[0],
                texto=r[1][:2000],
                titulo=(r[3] or "")[:200],
                padre=_padre(c, r[2]),
            )
        )
    seud = {}
    for l in open(
        os.path.join(RAIZ, "data/botlab/seudonimos.tsv"), encoding="utf8"
    ):
        p = l.rstrip("\n").split("\t")
        if len(p) > 3 and p[3] in CONTROL:
            seud[p[1]] = p[3]
    for idr, s in seud.items():
        for r in c.execute(
            "SELECT y.id, y.texto, y.padre_id, v.titulo FROM yt_comentario "
            "y LEFT JOIN yt_video v ON v.id = y.video_id "
            "WHERE y.autor_yt = ? AND y.desaparecido_en IS NULL AND y.texto "
            "IS NOT NULL",
            (idr,),
        ):
            out.append(
                dict(
                    id=f"c{len(out):05d}",
                    origen="control",
                    perfil=s,
                    msg=r[0],
                    texto=r[1][:2000],
                    titulo=(r[3] or "")[:200],
                    padre=_padre(c, r[2]),
                )
            )
    os.makedirs(SALIDA, exist_ok=True)
    with open(MUESTRA, "w", encoding="utf8") as f:
        for o in out:
            f.write(json.dumps(o, ensure_ascii=False) + "\n")
    print(
        f"Muestra: {sum(o['origen'] == 'muestra' for o in out)} mensajes al "
        "azar (uno por cuenta) + "
        f"{sum(o['origen'] == 'control' for o in out)} de control → {MUESTRA}"
    )


def _padre(c, pid):
    if not pid:
        return ""
    r = c.execute(
        "SELECT texto FROM yt_comentario WHERE id = ?", (pid,)
    ).fetchone()
    return (r[0] or "")[:600] if r else ""


def texto(it):
    t = f"Vídeo: {it['titulo']}\n"
    if it.get("padre"):
        t += f"Responde a este comentario: «{it['padre']}»\n"
    return t + f"\nComentario a evaluar:\n{it['texto']}"


def cargar():
    return [json.loads(l) for l in open(MUESTRA, encoding="utf8")]


def coste(items):
    t_in = sum(len(texto(i)) / 3.2 + len(SIS) / 3.2 + 40 for i in items)
    k = DESCUENTO / 1e6
    return dict(
        n=len(items),
        tokens_entrada=int(t_in),
        previsto=round(
            k * (t_in * PRECIO[0] + len(items) * SALIDA_TIPICA * PRECIO[1]), 2
        ),
        maximo=round(
            k * (t_in * PRECIO[0] + len(items) * MAX_TOKENS * PRECIO[1]), 2
        ),
    )


def lanzar(a):
    import anthropic

    if os.path.exists(LOTE) and not a.otra_vez:
        sys.exit(f"Ya hay un lote en {LOTE}")
    items = cargar()
    c = coste(items)
    print("Coste:", c)
    if c["previsto"] * 1.3 > a.tope:
        sys.exit(
            f"Previsto con margen ({round(c['previsto'] * 1.3, 2)} USD) "
            f"supera el tope ({a.tope})"
        )
    client = anthropic.Anthropic(max_retries=6)
    lote = client.messages.batches.create(
        requests=[
            {
                "custom_id": i["id"],
                "params": {
                    "model": MODELO,
                    "max_tokens": MAX_TOKENS,
                    "system": [
                        {
                            "type": "text",
                            "text": SIS,
                            "cache_control": {"type": "ephemeral"},
                        }
                    ],
                    "messages": [{"role": "user", "content": texto(i)}],
                    "output_config": {
                        "effort": "low",
                        "format": {"type": "json_schema", "schema": ESQ},
                    },
                },
            }
            for i in items
        ]
    )
    json.dump(
        dict(
            id=lote.id,
            n=len(items),
            creado=time.strftime("%Y-%m-%dT%H:%M:%S"),
            coste=c,
            tope=a.tope,
        ),
        open(LOTE, "w"),
        indent=1,
    )
    print(f"Lote {lote.id}: {lote.processing_status} · {len(items)} peticiones")


def recoger(a):
    import anthropic

    info = json.load(open(LOTE))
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
    gasto, malos, res = 0.0, collections.Counter(), []
    with open(ETIQ, "w", encoding="utf8") as f:
        for r in client.messages.batches.results(info["id"]):
            if r.result.type != "succeeded":
                malos[r.result.type] += 1
                continue
            m = r.result.message
            u = m.usage
            gasto += (
                DESCUENTO
                * (
                    (
                        u.input_tokens
                        + (u.cache_creation_input_tokens or 0) * 1.25
                        + (u.cache_read_input_tokens or 0) * 0.1
                    )
                    * PRECIO[0]
                    + u.output_tokens * PRECIO[1]
                )
                / 1e6
            )
            if m.stop_reason != "end_turn":
                malos[m.stop_reason] += 1
                continue
            try:
                d = json.loads(
                    next(bl.text for bl in m.content if bl.type == "text")
                )
            except Exception:
                malos["json"] += 1
                continue
            # «tipo» es de la etiqueta; el origen va aparte
            it = dict(items[r.custom_id])
            it["origen"] = it.pop("origen", it.pop("tipo", None))
            o = dict(it, **d, autor="asistente:claude (API)")
            res.append(o)
            f.write(json.dumps(o, ensure_ascii=False) + "\n")
    # «tipo» lo pisa la etiqueta de la API
    mu = [o for o in res if o["id"][0] in "mg"]
    rep = dict(
        lote=info["id"],
        gasto_usd=round(gasto, 3),
        fallos=dict(malos),
        n=len(mu),
        hostiles=round(sum(o["hostil"] for o in mu) / max(1, len(mu)), 3),
        por_tipo=dict(
            collections.Counter(o["tipo"] for o in mu if o["hostil"])
        ),
        por_dirigido=dict(
            collections.Counter(o["dirigido"] for o in mu if o["hostil"])
        ),
        control={
            p: f"{sum(o['hostil'] for o in res if o.get('perfil') == p)}/{sum(1 for o in res if o.get('perfil') == p)}"
            for p in CONTROL
        },
    )
    json.dump(
        rep,
        open(
            os.path.join(
                SALIDA,
                "informe_graves.json" if "graves" in ETIQ else "informe.json",
            ),
            "w",
        ),
        ensure_ascii=False,
        indent=1,
    )
    print(json.dumps(rep, ensure_ascii=False, indent=1))


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    sp = ap.add_subparsers(dest="cmd", required=True)
    p = sp.add_parser("muestra")
    p.add_argument("--n", type=int, default=1500)
    p.add_argument("--semilla", type=int, default=20261116)
    p.add_argument("--dirigida", action="store_true")
    p = sp.add_parser("estimar")
    p.add_argument("--dirigida", action="store_true")
    p = sp.add_parser("lanzar")
    p.add_argument("--tope", type=float, required=True)
    p.add_argument("--otra-vez", action="store_true")
    p.add_argument("--dirigida", action="store_true")
    p = sp.add_parser("recoger")
    p.add_argument("--esperar", action="store_true")
    p.add_argument("--tope", type=float, default=0)
    p.add_argument("--dirigida", action="store_true")
    a = ap.parse_args()
    if getattr(a, "dirigida", False):
        modo_dirigida()
    {
        "muestra": (
            muestra_dirigida if getattr(a, "dirigida", False) else muestra
        ),
        "estimar": lambda a: print(coste(cargar())),
        "lanzar": lanzar,
        "recoger": recoger,
    }[a.cmd](a)
