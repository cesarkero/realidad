"""Fuentes oficiales para contrastar afirmaciones de HECHOS con la API de
Anthropic (2026-11-10).

Para cada afirmación de tipo «dato» sin contraste, el modelo dice si se puede
contrastar con una serie oficial y cuál (clave de modelo/fuentes/series.csv u
organismo de modelo/acervo/organismos.csv), qué periodo y unidad consultar. El
modelo NUNCA escribe URLs: la URL la pone este script desde el catálogo; si
propone una serie u organismo que no está, sale «nuevo, sin verificar» y sin
URL. Todo es candidato (autor asistente:claude, sin verificar). No toca la base
ni la web: escribe en data/api/fuentes_<fecha>/.

Uso (desde la raíz del proyecto; python3 -I): python3 -I
procesos/30_analizar/api_fuentes.py --estimar                       # sin red:
recuento y coste previsto python3 -I procesos/30_analizar/api_fuentes.py
--muestra 100 --tope 2 --modelo haiku    # piloto (necesita la clave) (set -a; .
"${REALIDAD_PRIVADO:-$HOME/.realidad-privado}/.env"; set +a; .venv/bin/python -I
procesos/30_analizar/api_fuentes.py --muestra 100 --tope 2 --modelo sonnet)

Opciones: --grupo pendiente|sin_indicador|todos (por defecto todos) · --max N ·
--muestra N (estratificada, reproducible) · --tope USD (aborta ANTES de enviar
si el coste previsto lo supera) · --dir carpeta. Retoma: si <dir>/lote.id
existe, al relanzar espera y recoge ese lote sin reenviar ni repagar. Veredictos
guardados por hash del texto en data/api/fuentes_cache.jsonl (misma frase +
mismo prompt/modelo = no se repaga, ni entre ejecuciones ni entre programas
distintos)."""

import argparse, csv, hashlib, json, os, re, sqlite3, sys, time, datetime
import random, collections

RAIZ = os.getcwd()
DB = "data/realidad.sqlite"
CACHE = "data/api/fuentes_cache.jsonl"
VERSION = "fuentes-v1"
TAM = 20  # afirmaciones por petición
VENTANA = 15.0  # segundos de contexto a cada lado
CHARS_TOKEN = 3.3  # español, aproximado (conservador)
# tokens de salida por afirmación (JSON + razonamiento corto)
OUT_TOK = 150
# $/M tokens (entrada, salida), precio normal; el lote cuesta la mitad. Copia de
# PRECIO en procesos/30_analizar/api_validar.py.
PRECIO = {"claude-haiku-5-5": (0.10, 0.50), "claude-sonnet-5-5": (2.0, 10.0)}
MODELOS = {"haiku": "claude-haiku-5-5", "sonnet": "claude-sonnet-5-5"}
# Gasto real medido en la prueba del 2026-11-10 (Sonnet 5.5, lote, 20 por
# petición, ±15 s): referencia
REAL_SONNET = 0.00134


def leer_csv(p):
    with open(p, encoding="utf-8", newline="") as f:
        return list(csv.DictReader(f))


# ---------- catálogo ----------
def catalogo():
    ind = leer_csv("modelo/afirmaciones/indicadores.csv")
    org = leer_csv("modelo/acervo/organismos.csv")
    ser = {r["clave"]: r for r in leer_csv("modelo/fuentes/series.csv")}
    usadas = {r["serie"] for r in ind if r.get("serie")}
    for o in org:
        usadas |= {s for s in (o.get("series") or "").split(";") if s}
    claves = {
        k: r
        for k, r in ser.items()
        if k in usadas or "HECHOS" in (r.get("pestanas") or "")
    }
    return ind, org, claves


def texto_catalogo(ind, org, claves):
    L = ["SERIES OFICIALES DEL CATÁLOGO (clave | organismo | serie):"]
    for k, r in claves.items():
        L.append(f"- {k} | {r['organismo']} | {r['serie'][:110]}")
    L.append("\nORGANISMOS DEL CATÁLOGO:")
    L.append("; ".join(o["organismo"] for o in org))
    L.append("\nINDICADORES (tema → clave de serie):")
    for r in ind:
        if r.get("serie"):
            L.append(f"- {r['indicador']} → {r['serie']}")
    return "\n".join(L)


SIS_BASE = """Ayudas a una hemeroteca de fuentes primarias sobre política \
española. Recibes afirmaciones con cifras dichas en radio y televisión \
(transcripción automática, puede haber errores de oído). Para cada una decides \
con qué serie o publicación OFICIAL se podría contrastar la cifra.

Reglas:
- "contrastable" es true solo si la cifra describe una magnitud pública medida \
por un organismo oficial (INE, Seguridad Social, SEPE, Banco de España, \
Eurostat, Interior, BOE, CIS, ministerios, comunidades autónomas, \
ayuntamientos...). Es false para opiniones, cifras privadas, deporte, \
publicidad, cifras sin referente claro o frases cortadas.
- "categoria": "serie_catalogo" si encaja en una serie del catálogo (pon su \
clave en "serie_clave"); "organismo_catalogo" si el organismo está en el \
catálogo pero no hay clave de serie (serie_clave="ninguna", describe la serie \
en "serie_nombre"); "nuevo" si hace falta un organismo o serie que no está en \
el catálogo; "no_contrastable" si no se puede contrastar.
- "organismo": nombre exacto del catálogo si lo hay; si no, tu propuesta (se \
marcará como «nuevo, sin verificar»). NO escribas URLs.
- "serie_nombre": nombre de la serie o tabla oficial a consultar, corto. \
"periodo": mes, trimestre o año de la cifra según el contexto y la fecha de \
emisión (vacío si no se puede saber). "unidad": personas, euros, %, \
viviendas... "valor_dicho": la cifra dicha, normalizada.
- "ambito": territorio (España, comunidad, municipio...) si se deduce.
- "motivo": menos de 20 palabras. Sé conservador: si dudas, no_contrastable.
Responde solo con el JSON pedido, un resultado por id, en el mismo orden, sin \
saltarte ninguno."""


def esquema(claves, org):
    item = {
        "type": "object",
        "additionalProperties": False,
        "required": [
            "id",
            "contrastable",
            "categoria",
            "serie_clave",
            "organismo",
            "serie_nombre",
            "periodo",
            "unidad",
            "ambito",
            "valor_dicho",
            "motivo",
        ],
        "properties": {
            "id": {"type": "string"},
            "contrastable": {"type": "boolean"},
            "categoria": {
                "type": "string",
                "enum": [
                    "serie_catalogo",
                    "organismo_catalogo",
                    "nuevo",
                    "no_contrastable",
                ],
            },
            "serie_clave": {
                "type": "string",
                "enum": list(claves) + ["ninguna"],
            },
            "organismo": {"type": "string"},
            "serie_nombre": {"type": "string"},
            "periodo": {"type": "string"},
            "unidad": {"type": "string"},
            "ambito": {"type": "string"},
            "valor_dicho": {"type": "string"},
            "motivo": {"type": "string"},
        },
    }
    return {
        "type": "object",
        "additionalProperties": False,
        "required": ["resultados"],
        "properties": {"resultados": {"type": "array", "items": item}},
    }


# ---------- afirmaciones ----------
def indicador_de(ind):
    pats = []
    for r in ind:
        if r.get("patron"):
            try:
                pats.append((r["indicador"], re.compile(r["patron"], re.I)))
            except re.error:
                pass

    def f(lit):
        r = None
        for n, p in reversed(pats):  # como el triaje: gana el de menor «orden»
            if p.search(lit):
                r = n
        return r

    return f


def norm(t):
    return re.sub(r"\W+", " ", t.lower()).strip()


def hash_texto(lit, modelo):
    return hashlib.sha256(
        f"{VERSION}|{modelo}|{norm(lit)}".encode()
    ).hexdigest()[:20]


def cargar_afirmaciones(grupo, ind):
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    cond = {
        "pendiente": "a.estado = 'pendiente'",
        "sin_indicador": "(a.estado = 'no_comprobable' AND a.nota_contraste "
        "LIKE '%No casa con ningún indicador%')",
        "todos": "(a.estado = 'pendiente' OR (a.estado = 'no_comprobable' "
        "AND a.nota_contraste LIKE '%No casa con ningún indicador%'))",
    }[grupo]
    q = f"""SELECT a.id, a.origen_id, a.t_inicio, a.literal, a.cifras, a.estado,
            t.ruta_json,
            substr(COALESCE(f.fecha_publicacion, a.creado_en), 1, 10),
            COALESCE(f.titulo, '')
            FROM afirmacion a
            LEFT JOIN transcripcion t
            ON t.id = substr(a.origen_id, 1, instr(a.origen_id, '#') - 1)
            LEFT JOIN fuente f ON f.id = a.fuente_id
            WHERE a.tipo = 'dato' AND a.origen_tipo = 'transcripcion'
            AND {cond}"""
    f_ind = indicador_de(ind)
    out = []
    for i, o, t0, lit, cif, est, ruta, fecha, tit in con.execute(q):
        out.append(
            {
                "id": i,
                "origen": o,
                "t": t0,
                "literal": lit,
                "cifras": cif,
                "estado": est,
                "ruta": ruta,
                "fecha": fecha,
                "programa": tit[:80],
                "indicador": f_ind(lit) if est == "pendiente" else None,
                "grupo": "pendiente" if est == "pendiente" else "sin_indicador",
            }
        )
    return out


def poner_contexto(afs):
    por = collections.defaultdict(list)
    for a in afs:
        por[a["ruta"]].append(a)
    for ruta, lst in por.items():
        segs = []
        if ruta and os.path.exists(ruta):
            try:
                segs = json.load(open(ruta, encoding="utf-8")).get(
                    "segmentos", []
                )
            except (OSError, ValueError):
                segs = []
        for a in lst:
            try:
                ini, fin = (
                    int(x) for x in a["origen"].split("#")[1].split("-")
                )
                t0 = segs[ini]["inicio"]
                t1 = segs[min(fin, len(segs) - 1)]["fin"]
                a["contexto"] = " ".join(
                    s["texto"].strip()
                    for s in segs
                    if s["fin"] >= t0 - VENTANA and s["inicio"] <= t1 + VENTANA
                )
            except (ValueError, IndexError, KeyError):
                a["contexto"] = a["literal"]
        del segs
    return afs


def bloque(a):
    return (
        f"### id: {a['id']}\nEmisión: {a['fecha']} · "
        f"{a['programa']}\nAFIRMACIÓN: {a['literal']}\nCONTEXTO (±15 s): "
        f"{a['contexto']}\n"
    )


def tokens(t):
    return int(len(t) / CHARS_TOKEN) + 1


def estimar_coste(afs, sis_tok):
    n = len(afs)
    ent = sum(tokens(bloque(a)) for a in afs)
    peticiones = -(-n // TAM)
    # sistema casi siempre en caché
    ent_total = (
        ent + sis_tok * peticiones * 0.1 + sis_tok * 1.25 * min(peticiones, 1)
    )
    out = n * OUT_TOK
    r = {}
    for k, m in MODELOS.items():
        pin, pout = PRECIO[m]
        r[k] = 0.5 * (ent_total * pin + out * pout) / 1e6
    r["n"], r["ent_tok"], r["out_tok"], r["peticiones"] = (
        n,
        int(ent_total),
        out,
        peticiones,
    )
    return r


def deduplicar(afs, modelo):
    vistos, unicas = {}, []
    for a in afs:
        h = hash_texto(a["literal"], modelo)
        a["hash"] = h
        if h not in vistos:
            vistos[h] = a
            unicas.append(a)
    return unicas


def muestra(afs, n, semilla=20261110):
    """Estratificada: reparte n entre indicadores (pendientes) y «sin
    indicador», a partes casi iguales."""
    rnd = random.Random(semilla)
    est = collections.defaultdict(list)
    for a in afs:
        est[a["indicador"] or "(sin indicador)"].append(a)
    for l in est.values():
        rnd.shuffle(l)
    sal, claves = [], sorted(est, key=lambda k: -len(est[k]))
    while len(sal) < n and any(est.values()):
        for k in claves:
            if est[k] and len(sal) < n:
                sal.append(est[k].pop())
    return sal


# ---------- ejecución ----------
def cache_leer():
    c = {}
    if os.path.exists(CACHE):
        for l in open(CACHE, encoding="utf-8"):
            try:
                x = json.loads(l)
                c[x["hash"]] = x
            except ValueError:
                pass
    return c


def validar(res, claves, org_nombres, claves_url, org_url):
    """Pone la URL desde el catálogo y marca lo no verificado. El modelo no
    aporta URLs."""
    cat = res.get("categoria")
    clave = res.get("serie_clave")
    out = dict(res)
    out["url"] = None
    if cat == "serie_catalogo" and clave in claves:
        out["url"] = claves_url.get(clave) or None
        out["estado_fuente"] = "catalogo"
        out["organismo"] = claves[clave]["organismo"]
    elif cat == "organismo_catalogo" and res.get("organismo") in org_nombres:
        out["url"] = org_url.get(res["organismo"]) or None
        out["estado_fuente"] = "organismo del catalogo; serie por verificar"
        out["serie_clave"] = "ninguna"
    elif cat in ("serie_catalogo", "organismo_catalogo", "nuevo"):
        out["estado_fuente"] = "nuevo, sin verificar"
        out["serie_clave"] = "ninguna"
    else:
        out["estado_fuente"] = "no contrastable"
    out["autor"] = "asistente:claude"
    return out


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--estimar", action="store_true")
    ap.add_argument(
        "--grupo",
        default="todos",
        choices=["pendiente", "sin_indicador", "todos"],
    )
    ap.add_argument("--max", type=int)
    ap.add_argument("--muestra", type=int)
    ap.add_argument(
        "--ids",
        help="fichero con los ids a usar (un id por línea, o un "
        "resultados.jsonl de otra pasada): misma muestra para comparar "
        "modelos",
    )
    ap.add_argument(
        "--tope",
        type=float,
        help="USD: aborta antes de enviar si el coste previsto lo supera",
    )
    ap.add_argument("--modelo", default="haiku", choices=list(MODELOS))
    ap.add_argument("--dir")
    a = ap.parse_args()
    modelo = MODELOS[a.modelo]

    ind, org, claves = catalogo()
    org_nombres = {o["organismo"] for o in org}
    org_url = {o["organismo"]: o["url"] for o in org}
    claves_url = {
        k: r["url"]
        for k, r in claves.items()
        if r.get("url", "").startswith("http")
    }
    sis = SIS_BASE + "\n\n" + texto_catalogo(ind, org, claves)
    sis_tok = tokens(sis)

    afs = cargar_afirmaciones(a.grupo, ind)
    if a.ids:
        quiero = set()
        for l in open(a.ids, encoding="utf-8"):
            l = l.strip()
            if l:
                quiero.add(json.loads(l)["id"] if l.startswith("{") else l)
        afs = [x for x in afs if x["id"] in quiero]
        print(f"--ids: {len(afs)} de {len(quiero)} ids siguen sin contraste")
    elif a.muestra:
        afs = muestra(afs, a.muestra)
    elif a.max:
        afs = afs[: a.max]
    afs = poner_contexto(afs)

    if a.estimar:
        print(
            "Afirmaciones sin contraste (tipo dato, de transcripción): "
            f"{len(afs)}"
        )
        for g, n in collections.Counter(x["grupo"] for x in afs).items():
            print(f"  {g}: {n}")
        top = collections.Counter(
            x["indicador"] for x in afs if x["indicador"]
        ).most_common(8)
        print(
            "  pendientes por indicador:", ", ".join(f"{k} {v}" for k, v in top)
        )
        unicas = deduplicar(afs, modelo)
        c = cache_leer()
        nuevas = [x for x in unicas if x["hash"] not in c]
        print(
            f"Textos distintos: {len(unicas)} · ya en caché: "
            f"{len(unicas) - len(nuevas)} · por pagar: {len(nuevas)}"
        )
        print(
            f"Sistema+catálogo: ~{sis_tok} tokens ({len(claves)} series, "
            f"{len(org)} organismos)"
        )
        for etiqueta, lote in (
            ("TODO lo por pagar", nuevas),
            (
                "Solo pendientes con indicador",
                [x for x in nuevas if x["grupo"] == "pendiente"],
            ),
            (
                "Piloto de 100",
                muestra(nuevas, 100) if len(nuevas) > 100 else nuevas,
            ),
        ):
            r = estimar_coste(lote, sis_tok)
            print(
                f"{etiqueta}: {r['n']} afirmaciones · ~{r['ent_tok']:,} "
                f"tokens de entrada · ~{r['out_tok']:,} de salida · "
                f"{r['peticiones']} peticiones · Haiku {r['haiku']:.2f} USD "
                f"· Sonnet {r['sonnet']:.2f} USD (lote, -50 %)"
            )
            print(
                "    referencia medida: Sonnet "
                f"{len(lote) * REAL_SONNET:.2f} USD a {REAL_SONNET} "
                "USD/afirmación (prueba 2026-11-10)"
            )
        return

    carpeta = a.dir or f"data/api/fuentes_{datetime.date.today().isoformat()}"
    os.makedirs(carpeta, exist_ok=True)
    f_id, f_pet, f_res = (
        f"{carpeta}/{n}"
        for n in ("lote.id", "peticiones.json", "resultados.jsonl")
    )
    if not os.environ.get("ANTHROPIC_API_KEY"):
        sys.exit(
            "Falta ANTHROPIC_API_KEY: lanza con "
            "procesos/90_mantener/api_lanzar.sh"
        )
    import anthropic
    from anthropic.types.message_create_params import (
        MessageCreateParamsNonStreaming,
    )
    from anthropic.types.messages.batch_create_params import Request

    client = anthropic.Anthropic(max_retries=6)

    if os.path.exists(f_id):  # retoma
        bid = open(f_id).read().strip()
        grupos = json.load(open(f_pet))
        print("retomo lote", bid, flush=True)
    else:
        unicas = deduplicar(afs, modelo)
        c = cache_leer()
        nuevas = [x for x in unicas if x["hash"] not in c]
        r = estimar_coste(nuevas, sis_tok)
        coste = r[a.modelo]
        print(
            f"Por pagar: {len(nuevas)} · coste previsto {coste:.2f} USD "
            f"({a.modelo}, lote)",
            flush=True,
        )
        if not nuevas:
            print("Nada nuevo: todo en caché.")
            return
        if a.tope is not None and coste > a.tope:
            sys.exit(
                f"ABORTADO: previsto {coste:.2f} USD > tope {a.tope:.2f} "
                "USD. No se ha enviado nada. Usa --max o --muestra."
            )
        grupos = {
            f"g{i:04d}": [
                {"id": x["id"], "hash": x["hash"], "literal": x["literal"]}
                for x in nuevas[i : i + TAM]
            ]
            for i in range(0, len(nuevas), TAM)
        }
        por_id = {x["id"]: x for x in nuevas}
        esq = esquema(claves, org_nombres)
        reqs = [
            Request(
                custom_id=k,
                params=MessageCreateParamsNonStreaming(
                    model=modelo,
                    max_tokens=16000,
                    system=[
                        {
                            "type": "text",
                            "text": sis,
                            "cache_control": {"type": "ephemeral"},
                        }
                    ],
                    messages=[
                        {
                            "role": "user",
                            "content": "\n".join(
                                bloque(por_id[g["id"]]) for g in grp
                            ),
                        }
                    ],
                    output_config={
                        "effort": "low",
                        "format": {"type": "json_schema", "schema": esq},
                    },
                ),
            )
            for k, grp in grupos.items()
        ]
        json.dump(grupos, open(f_pet, "w"), ensure_ascii=False)
        bid = client.messages.batches.create(requests=reqs).id
        open(f_id, "w").write(bid)
        print("lote enviado", bid, flush=True)
    while True:
        b = client.messages.batches.retrieve(bid)
        if b.processing_status == "ended":
            break
        print(
            time.strftime("%H:%M"),
            b.processing_status,
            "en curso:",
            b.request_counts.processing,
            flush=True,
        )
        time.sleep(60)
    print(
        "terminado · bien:",
        b.request_counts.succeeded,
        "con error:",
        b.request_counts.errored,
        flush=True,
    )

    pin, pout = PRECIO[modelo]
    total, n_ok = 0.0, 0
    with (
        open(CACHE, "a", encoding="utf-8") as fc,
        open(f_res, "w", encoding="utf-8") as fr,
    ):
        for r in client.messages.batches.results(bid):
            grp = grupos[r.custom_id]
            if r.result.type != "succeeded":
                continue
            m = r.result.message
            u = m.usage
            ent = (
                (u.input_tokens or 0)
                + (u.cache_creation_input_tokens or 0) * 1.25
                + (u.cache_read_input_tokens or 0) * 0.1
            )
            c = 0.5 * (ent * pin + (u.output_tokens or 0) * pout) / 1e6
            total += c
            txt = next((x.text for x in m.content if x.type == "text"), "{}")
            try:
                res = {x["id"]: x for x in json.loads(txt)["resultados"]}
            except (ValueError, KeyError):
                res = {}
            for g in grp:
                x = res.get(g["id"])
                if not x:
                    continue
                fila = {
                    "hash": g["hash"],
                    "id": g["id"],
                    "modelo": modelo,
                    "version": VERSION,
                    "coste": c / len(grp),
                    "res": validar(x, claves, org_nombres, claves_url, org_url),
                }
                fc.write(json.dumps(fila, ensure_ascii=False) + "\n")
                fr.write(json.dumps(fila, ensure_ascii=False) + "\n")
                n_ok += 1
    print(
        f"TOTAL {total:.4f} USD · {n_ok} veredictos → {f_res} (y {CACHE})",
        flush=True,
    )


if __name__ == "__main__":
    main()
