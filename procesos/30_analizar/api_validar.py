"""Validar las afirmaciones de HECHOS con la API de Anthropic, POR GRUPO
(producción; método: plan_hechos.md, prueba 3).

Los políticos repiten las mismas cifras: se juzga un representante por grupo y
el veredicto se propaga a los miembros. Siempre en lote (Message Batches, -50
%), 20 por petición, instrucciones en caché de prompt. Todo es candidato
asistente:claude, sin verificar. No toca la base ni la web. Ejecutar con
.venv/bin/python (el python3 del sistema no tiene `anthropic`; --estimar y
--exportar no necesitan clave ni red).

Fases: --fase ficha   Haiku extrae, por TEXTO distinto de tipo dato, una ficha
canónica (variable, ámbito, valor, unidad, periodo). Sirve de clave de grupo con
--grupos ficha (cuesta céntimos: solo literal + fecha). --fase haiku   Haiku 5.5
juzga un representante por grupo (¿es afirmación política que seguir? tipo,
núcleo...). --fase sonnet  Sonnet 5.5 solo sobre los grupos que Haiku dio por
válidos (vale=true), contexto ±15 s.

Agrupación (separada del resto; el principal puede cambiarla sin tocar el
script): --grupos texto   (defecto) un grupo por texto normalizado idéntico.
--grupos tabla   afirmacion_grupo de la base (afirmaciones_agrupar(): indicador
+ cifras + mes; solo datos comprobables; el resto, por texto). OJO: puede juntar
datos distintos con la misma cifra. --grupos ficha   clave canónica de la fase
ficha (variable|ámbito|valor a 2 cifras|unidad|periodo); sin ficha, por texto.
--grupos-csv F   CSV afirmacion_id,grupo (lo que salga de otra agrupación); lo
no listado, por texto. La función `lista_grupos(afs, a)` devuelve [{grupo, rep,
n_miembros, ids}] y es el único punto de entrada. Representante: el miembro con
texto de 8-60 palabras más largo (frase completa, no un trozo ni un párrafo).

Selección gratis (antes de pagar): transcripciones (no comentarios YT); fuera lo
plegado en la ficha de HECHOS (publicidad, desconexión local, deportes:
intervalos «publicidad» de web/datos/hechos/<pieza>.json); fuera lo que el
triaje ya oculta (cuña, deporte, cifras sin unidad, suceso sin alcance) y las
«frases mal cortadas» (con --con-cortadas se incluyen); fuera lo de menos de 6
palabras. Se mantienen «sin indicador», «otro país» y «encuesta»: «vale» es otra
pregunta que la de si hay serie oficial. Caché por (fase, clave) en
data/api/validar_cache.jsonl: no se repaga entre ejecuciones. clave = grupo
(haiku, sonnet) o hash del texto (ficha).

Opciones: --muestra N (reproducible; se fija en <dir>/muestra.json) · --max N ·
--tope USD (aborta ANTES de enviar) · --dir · --estimar (da coste por dato y por
grupo) · --p-valida X (fracción válida esperada de Haiku, 0,60 en la prueba) ·
--exportar (sin red: <dir>/veredicto_grupo.csv, validacion.csv extendido a los
miembros y ficha.csv). Retoma: <dir>/<fase>_lote.id; terminado pasa a .hecho; lo
que quedó sin veredicto se repite relanzando. Salida:
<dir>/resultados_<fase>.jsonl, un renglón por grupo (o texto), campo `coste` en
USD (lo suma el monitor)."""

import argparse, collections, csv, datetime, hashlib, json, math, os, random, re
import sqlite3, sys, time

DB = "data/realidad.sqlite"
CACHE = os.environ.get("VALIDAR_CACHE", "data/api/validar_cache.jsonl")
VERSION = "validar-v1"
TAM = 20
VENTANA = 15.0
CHARS_TOKEN = 3.3
# salida por ítem; calibrado con la prueba 3 (Sonnet 0,00134 USD)
OUT_TOK = {"haiku": 190, "sonnet": 190, "ficha": 70, "ficha2": 90}
# $/M, precio normal; lote = mitad
PRECIO = {"claude-haiku-5-5": (0.10, 0.50), "claude-sonnet-5-5": (2.0, 10.0)}
MODELOS = {
    "ficha": "claude-haiku-5-5",
    "ficha2": "claude-haiku-5-5",
    "haiku": "claude-haiku-5-5",
    "sonnet": "claude-sonnet-5-5",
}
TRIAJE_FUERA = re.compile(
    r"Cuña publicitaria|Deporte o espectáculo|Cifras sin unidad|Suceso sin "
    r"alcance"
)
TRIAJE_CORTADA = re.compile(r"Frase mal cortada")

SIS_FICHA = """Para una hemeroteca de fuentes primarias sobre política \
española recibes afirmaciones con cifras dichas en radio y televisión \
(transcripción automática, puede haber errores de oído). Para cada una extrae \
una FICHA CANÓNICA de la cifra principal, de modo que la misma magnitud dicha \
por distintas personas, con otras palabras o redondeada, dé la misma ficha.
- variable: magnitud medida, en minúsculas, sin tildes, snake_case y genérica \
(p. ej. "paro_registrado", "precio_alquiler_medio", \
"viviendas_publicas_prometidas", "ipc_interanual"). Sin nombres de personas ni \
verbos.
- ambito: territorio o colectivo concreto al que se refiere ("espana", \
"madrid", "andalucia", "jovenes"...), minúsculas sin tildes; "espana" si no se \
dice otro; "desconocido" si no se sabe.
- ambito_tipo: espana | ccaa | provincia | municipio | ue | otro_pais | \
colectivo | desconocido.
- aproximacion: exacto | aproximado (casi, unos, alrededor de, redondeo \
evidente) | cota_minima (más de, al menos) | cota_maxima (menos de, como mucho).
- tiene_valor: false si no hay una cifra concreta que medir (cifras sin \
referente, deporte, publicidad, frase cortada).
- valor_num: la cifra principal como número (porcentajes en puntos: 4,9 % -> \
4.9; "un millón" -> 1000000); 0 si tiene_valor es false.
- unidad: "porcentaje", "personas", "euros", "viviendas", "euros_mes"... \
minúsculas sin tildes.
- periodo: periodo de la cifra según el texto y la fecha de emisión, formato \
"2026", "2026-10", "2026T3" o "desconocido".
Responde solo con el JSON pedido, un resultado por id, en el mismo orden, sin \
saltarte ninguno."""
ESQ_FICHA = {
    "type": "object",
    "additionalProperties": False,
    "required": ["resultados"],
    "properties": {
        "resultados": {
            "type": "array",
            "items": {
                "type": "object",
                "additionalProperties": False,
                "required": [
                    "id",
                    "variable",
                    "ambito",
                    "ambito_tipo",
                    "tiene_valor",
                    "valor_num",
                    "unidad",
                    "periodo",
                    "aproximacion",
                ],
                "properties": {
                    "id": {"type": "string"},
                    "variable": {"type": "string"},
                    "ambito": {"type": "string"},
                    "ambito_tipo": {
                        "type": "string",
                        "enum": [
                            "espana",
                            "ccaa",
                            "provincia",
                            "municipio",
                            "ue",
                            "otro_pais",
                            "colectivo",
                            "desconocido",
                        ],
                    },
                    "aproximacion": {
                        "type": "string",
                        "enum": [
                            "exacto",
                            "aproximado",
                            "cota_minima",
                            "cota_maxima",
                        ],
                    },
                    "tiene_valor": {"type": "boolean"},
                    "valor_num": {"type": "number"},
                    "unidad": {"type": "string"},
                    "periodo": {"type": "string"},
                },
            },
        }
    },
}


def sis_ficha2():
    """Ficha v2 (propuesta para la pasada completa, 2026-11-10): `indicador`
    de vocabulario CERRADO (modelo/afirmaciones/indicadores.csv + «otro»),
    `subtipo`
    (total|variacion|tasa|prevision|propuesta|porcentaje_sobre_otro...) y
    `variable_libre` solo para «otro» o para precisar. La clave de grupo usa
    indicador+subtipo en vez del texto libre, que fallaba al juntar
    sinónimos."""
    ind = [
        r["indicador"]
        for r in csv.DictReader(
            open("modelo/afirmaciones/indicadores.csv", encoding="utf-8")
        )
    ]
    ind = list(dict.fromkeys(ind)) + ["otro"]
    sis = SIS_FICHA.replace(
        "- variable: magnitud medida, en minúsculas, sin tildes, snake_case "
        "y genérica (p. ej. \"paro_registrado\", "
        "\"precio_alquiler_medio\", \"viviendas_publicas_prometidas\", "
        "\"ipc_interanual\"). Sin nombres de personas ni verbos.",
        "- indicador: elige UNO de esta lista cerrada, el que mejor "
        "describa la magnitud; \"otro\" solo si ninguno encaja: "
        + "; ".join(ind)
        + ".\n- subtipo: total | variacion | tasa | porcentaje_sobre_otro | "
        "prevision | propuesta | objetivo | otro (qué es la cifra "
        "respecto al indicador: el nivel, su variación, una previsión, "
        "una propuesta...).\n- variable: variable_libre, magnitud "
        "medida en snake_case minúsculas sin tildes (p. ej. "
        "\"muertos_naufragio_cayuco\"); sin nombres de personas ni "
        "verbos.",
    )
    assert sis != SIS_FICHA
    item = ESQ_FICHA["properties"]["resultados"]["items"]
    props = dict(
        item["properties"],
        indicador={"type": "string", "enum": ind},
        subtipo={
            "type": "string",
            "enum": [
                "total",
                "variacion",
                "tasa",
                "porcentaje_sobre_otro",
                "prevision",
                "propuesta",
                "objetivo",
                "otro",
            ],
        },
    )
    esq = {
        "type": "object",
        "additionalProperties": False,
        "required": ["resultados"],
        "properties": {
            "resultados": {
                "type": "array",
                "items": {
                    "type": "object",
                    "additionalProperties": False,
                    "required": item["required"] + ["indicador", "subtipo"],
                    "properties": props,
                },
            }
        },
    }
    return sis, esq


# Fases haiku y sonnet: instrucciones y esquema de la prueba del 10-11 (antes en
# api_prueba.py y api_lote_prueba.py, archivados en procesos/99_archivo/py/ el
# 2026-11-24). El texto no cambia: es el mismo que validó la prueba 3.
SIS_A = """Revisas afirmaciones extraídas por reglas de transcripciones \
automáticas (Whisper) de radio y televisión española, para una hemeroteca de \
fuentes primarias sobre política.
Una afirmación vale si alguien dice algo sobre asuntos públicos (política, \
economía, sociedad, instituciones) que se pueda contrastar o seguir:
- dato: una cifra o hecho comprobable con fuentes oficiales (paro, IPC, \
presupuestos, votos, leyes, sucesos públicos).
- prediccion: anuncia algo concreto sobre el futuro público que podrá \
comprobarse ("el Gobierno aprobará X en marzo"). No vale el futuro trivial o \
de conversación ("ahora te lo paso", "lo va a subir a…").
- mensaje: tesis política sin cifra ("este Gobierno ha fracasado en vivienda").
- propuesta: medida concreta que alguien propone hacer.
No valen: deportes, publicidad, tráfico y tiempo, chistes, saludos, \
conversación entre presentadores, preguntas sin respuesta, frases cortadas.
El texto viene de ASR: puede haber errores de oído; júzgalo por el sentido.
Responde solo con el JSON pedido. "nucleo" es la parte comprobable, \
reformulada en una frase corta en castellano (vacío si no vale). "motivo" en \
menos de 20 palabras."""
ESQ_A = {
    "type": "object",
    "additionalProperties": False,
    "required": ["vale", "tipo", "ambito", "comprobable", "nucleo", "motivo"],
    "properties": {
        "vale": {"type": "boolean"},
        "tipo": {
            "type": "string",
            "enum": ["dato", "prediccion", "mensaje", "propuesta", "ninguno"],
        },
        "ambito": {
            "type": "string",
            "enum": [
                "politica_publica",
                "economia",
                "sociedad",
                "deporte",
                "publicidad",
                "conversacion",
                "otro",
            ],
        },
        "comprobable": {"type": "boolean"},
        "nucleo": {"type": "string"},
        "motivo": {"type": "string"},
    },
}
# En lote: varias afirmaciones por petición, cada una con su id.
SIS_LOTE = (
    SIS_A
    + "\n\nRecibirás varias afirmaciones, cada una con su id. Devuelve un "
    "resultado por cada id, en el mismo orden, sin saltarte ninguna; "
    "júzgalas de forma independiente."
)
ESQ_LOTE = {
    "type": "object",
    "additionalProperties": False,
    "required": ["resultados"],
    "properties": {
        "resultados": {
            "type": "array",
            "items": {
                **ESQ_A,
                "required": ["id"] + ESQ_A["required"],
                "properties": {"id": {"type": "string"}, **ESQ_A["properties"]},
            },
        }
    },
}


def norm(t):
    return re.sub(r"\W+", " ", t.lower()).strip()


def texto_hash(lit):
    return hashlib.sha256(f"{VERSION}|{norm(lit)}".encode()).hexdigest()[:20]


def tokens(t):
    return int(len(t) / CHARS_TOKEN) + 1


# ---------- selección ----------
_iv = {}


def _intervalos(pid):
    if pid not in _iv:
        try:
            _iv[pid] = [
                (x["desde"] - 0.5, x["hasta"] + 0.5)
                for x in json.load(
                    open(f"web/datos/hechos/{pid}.json", encoding="utf-8")
                ).get("publicidad")
                or []
            ]
        except (OSError, ValueError, KeyError):
            _iv[pid] = []
    return _iv[pid]


def seleccionar(con_cortadas=False):
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    q = """SELECT a.id, a.origen_id, a.t_inicio, a.literal, a.tipo,
            a.nota_contraste, a.contrastado_por,
            a.quien_literal, t.ruta_json, t.fuente_id,
            substr(a.creado_en, 1, 10)
           FROM afirmacion a
           JOIN transcripcion t
           ON t.id = substr(a.origen_id, 1, instr(a.origen_id, '#') - 1)
           WHERE a.origen_tipo = 'transcripcion'"""
    # pieza no tiene índice por fuente_id: se carga aparte (un LEFT JOIN por
    # fila tarda minutos)
    piezas = {
        f: (pid, tit or "", (pub or "")[:10])
        for f, pid, tit, pub in con.execute(
            "SELECT fuente_id, id, titulo, publicado_en FROM pieza WHERE "
            "fuente_id IS NOT NULL"
        )
    }
    cuenta, out = collections.Counter(), []
    for i, o, t0, lit, tipo, nota, por, quien, ruta, fid, creado in con.execute(
        q
    ):
        pid, tit, fecha = piezas.get(fid, (None, "", creado))
        fecha = fecha or creado
        cuenta["total"] += 1
        nota = nota or ""
        if por == "regla:triaje-v1" and TRIAJE_FUERA.search(nota):
            cuenta["triaje_oculto"] += 1
            continue
        if (
            not con_cortadas
            and por == "regla:triaje-v1"
            and TRIAJE_CORTADA.search(nota)
        ):
            cuenta["frase_cortada"] += 1
            continue
        if len(lit.split()) < 6:
            cuenta["muy_corta"] += 1
            continue
        if (
            pid
            and t0 is not None
            and any(d <= t0 <= h for d, h in _intervalos(pid))
        ):
            cuenta["plegada"] += 1
            continue
        out.append(
            {
                "id": i,
                "origen": o,
                "t": t0,
                "literal": lit,
                "tipo_regla": tipo,
                "quien": quien or "?",
                "ruta": ruta,
                "programa": tit[:80],
                "fecha": fecha,
                "th": texto_hash(lit),
            }
        )
    cuenta["candidatas (datos)"] = len(out)
    cuenta["  de ellas tipo dato"] = sum(
        1 for x in out if x["tipo_regla"] == "dato"
    )
    return out, cuenta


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
                a["contexto"] = "\n".join(
                    f"[{int(s['inicio'])}s · {s.get('hablante') or '?'}] "
                    f"{s['texto'].strip()}"
                    for s in segs
                    if s["fin"] >= t0 - VENTANA and s["inicio"] <= t1 + VENTANA
                )
            except (ValueError, IndexError, KeyError):
                a["contexto"] = a["literal"]
        del segs
    return afs


def bloque(a, fase):
    if fase in ("ficha", "ficha2"):
        return (
            f"### id: {a['id']}\nEmisión: {a['fecha']}\nAFIRMACIÓN: "
            f"{a['literal']}\n"
        )
    return (
        f"### id: {a['id']}\nPrograma: {a['programa']}\nQuién (voz de la "
        f"diarización): {a['quien']}\n"
        f"AFIRMACIÓN:\n{a['literal']}\nCONTEXTO (±15 "
        f"s):\n{a.get('contexto', a['literal'])}\n"
    )


# ---------- caché ----------
def cache_leer():
    c = {}
    if os.path.exists(CACHE):
        for l in open(CACHE, encoding="utf-8"):
            try:
                x = json.loads(l)
                c[(x["fase"], x["clave"])] = x
            except (ValueError, KeyError):
                pass
    return c


# ---------- agrupación (único punto de entrada: lista_grupos) ----------
def sig2(v):
    return 0.0 if not v else round(v, 1 - int(math.floor(math.log10(abs(v)))))


def clave_ficha(r):
    if not r.get("tiene_valor") or not r.get("variable"):
        return None
    var = r["variable"].strip().lower()
    # ficha2: vocabulario cerrado
    if r.get("indicador") and r["indicador"] != "otro":
        var = (
            "ind:"
            + r["indicador"]
            + ("|" + (r.get("subtipo") or "") if r.get("subtipo") else "")
        )
    k = "|".join(
        [
            var,
            (r.get("ambito") or "").strip().lower(),
            repr(sig2(r.get("valor_num") or 0)),
            (r.get("unidad") or "").strip().lower(),
            (r.get("periodo") or "").strip().lower(),
        ]
    )
    return "f_" + hashlib.md5(k.encode()).hexdigest()[:12]


def grupo_de(afs, a, cache):
    """{afirmacion_id: grupo} según --grupos. Lo que no tenga grupo en el
    modo elegido cae al grupo de su texto."""
    g = {x["id"]: "t_" + x["th"] for x in afs}
    if a.grupos_csv:
        for f in csv.DictReader(open(a.grupos_csv, encoding="utf-8")):
            if f["afirmacion_id"] in g:
                g[f["afirmacion_id"]] = f["grupo"]
    elif a.grupos == "tabla":
        con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
        for i, gr in con.execute(
            "SELECT afirmacion_id, grupo FROM afirmacion_grupo"
        ):
            if i in g:
                g[i] = gr
    elif a.grupos in ("ficha", "ficha2"):
        for x in afs:
            f = cache.get((a.grupos, x["th"]))
            k = clave_ficha(f["res"]) if f else None
            if k:
                g[x["id"]] = k
    return g


def elegir_rep(miembros):
    ok = [m for m in miembros if 8 <= len(m["literal"].split()) <= 60]
    return (
        max(ok, key=lambda m: (len(m["literal"].split()), m["id"]))
        if ok
        else min(miembros, key=lambda m: (len(m["literal"]), m["id"]))
    )


def lista_grupos(afs, a, cache):
    """Entrada del juicio: [{grupo, rep, n_miembros, ids}]. Cambiar la
    agrupación = cambiar solo esta función o el CSV."""
    g = grupo_de(afs, a, cache)
    por = collections.defaultdict(list)
    for x in afs:
        por[g[x["id"]]].append(x)
    return [
        {
            "grupo": k,
            "rep": elegir_rep(v),
            "n_miembros": len(v),
            "ids": [m["id"] for m in v],
        }
        for k, v in sorted(por.items())
    ]


def estimar_coste(n, tok_item, fase, sis_tok):
    pet = -(-n // TAM) if n else 0
    ent = n * tok_item + sis_tok * pet * 0.1 + sis_tok * 1.25
    out = n * OUT_TOK[fase]
    pin, pout = PRECIO[MODELOS[fase]]
    return {
        "n": n,
        "peticiones": pet,
        "ent_tok": int(ent),
        "out_tok": out,
        "usd": 0.5 * (ent * pin + out * pout) / 1e6,
    }


def carpeta_de(a):
    return a.dir or f"data/api/validar_{datetime.date.today().isoformat()}"


def preparar(a):
    """Ítems por pagar de la fase: dicts con id (rep), clave, ids,
    literal... Devuelve (pend, resumen, grupos, afs)."""
    afs, cuenta = seleccionar(a.con_cortadas)
    cache = cache_leer()
    if a.fase in ("ficha", "ficha2"):
        datos = [x for x in afs if x["tipo_regla"] == "dato"]
        vistos = {}
        for x in datos:
            vistos.setdefault(x["th"], x)
        ids_th = collections.defaultdict(list)
        for m in datos:
            ids_th[m["th"]].append(m["id"])
        items = [
            dict(x, clave=th, ids=ids_th[th], n_miembros=len(ids_th[th]))
            for th, x in sorted(vistos.items())
        ]
        cuenta["datos"], cuenta["textos_distintos (ficha)"] = (
            len(datos),
            len(items),
        )
        grupos = None
    else:
        grupos = lista_grupos(afs, a, cache)
        items = [
            dict(
                g["rep"],
                clave=g["grupo"],
                ids=g["ids"],
                n_miembros=g["n_miembros"],
            )
            for g in grupos
        ]
        cuenta["datos_o_afirmaciones"], cuenta["grupos"] = len(afs), len(grupos)
        cuenta["modo_agrupacion"] = "csv" if a.grupos_csv else a.grupos
    if a.piloto and a.fase in ("ficha", "ficha2"):
        items = piloto_ficha(items, a.piloto)
        cuenta["piloto"] = (
            f"{len(items)} textos (grandes y ambiguos de la clave actual + "
            "estratificado por indicador)"
        )
    if a.muestra:
        mf = f"{carpeta_de(a)}/muestra.json"
        if os.path.exists(mf):
            fijados = set(json.load(open(mf)))
        else:
            tmp = sorted(items, key=lambda x: x["clave"])
            random.Random(20261110).shuffle(tmp)
            fijados = (
                {x["clave"] for x in tmp[: a.muestra]}
                if a.fase != "sonnet"
                else set()
            )
            if not a.estimar and a.fase != "sonnet":
                os.makedirs(carpeta_de(a), exist_ok=True)
                json.dump(sorted(fijados), open(mf, "w"))
        if fijados:
            items = [x for x in items if x["clave"] in fijados]
    if a.max:
        items = items[: a.max]
    if a.fase == "sonnet":
        juzg = [x for x in items if ("haiku", x["clave"]) in cache]
        base = [
            x
            for x in juzg
            if cache[("haiku", x["clave"])]["res"].get("vale") is True
        ]
        cuenta["haiku_juzgados"], cuenta["haiku_validos"] = len(juzg), len(base)
        pend = [x for x in base if ("sonnet", x["clave"]) not in cache]
        if a.estimar and not juzg:
            sin = [x for x in items if ("sonnet", x["clave"]) not in cache]
            pend = sin[: int(len(sin) * a.p_valida)]
            cuenta["estimado_con_p_valida"] = a.p_valida
    else:
        pend = [x for x in items if (a.fase, x["clave"]) not in cache]
    cuenta["ya_en_cache"] = max(
        0,
        (len(items) if a.fase != "sonnet" else cuenta.get("haiku_validos", 0))
        - len(pend),
    )
    return pend, cuenta, grupos, afs


def piloto_ficha(items, n, grandes=12, por_grande=12):
    """Datos pendientes con indicador (están en afirmacion_grupo). Mete a
    propósito los `grandes` grupos más numerosos de la clave actual (hasta
    `por_grande` textos distintos de cada uno, para ver si la ficha los
    separa) y completa hasta n repartiendo entre indicadores, de forma
    reproducible."""
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    gm = {
        i: (g, ind)
        for i, g, ind in con.execute(
            "SELECT g.afirmacion_id, g.grupo, g.indicador FROM "
            "afirmacion_grupo g JOIN afirmacion a ON a.id = "
            "g.afirmacion_id "
            "WHERE a.estado = 'pendiente' AND g.indicador != 'cita a un "
            "organismo'"
        )
    }
    pool = [x for x in items if any(i in gm for i in x["ids"])]
    rnd = random.Random(20261110)
    por_g = collections.defaultdict(list)
    for x in pool:
        por_g[gm[next(i for i in x["ids"] if i in gm)][0]].append(x)
    top = sorted(por_g, key=lambda g: -sum(v["n_miembros"] for v in por_g[g]))[
        :grandes
    ]
    sel = {}
    for g in top:
        l = sorted(por_g[g], key=lambda x: x["clave"])
        rnd.shuffle(l)
        for x in l[:por_grande]:
            sel[x["clave"]] = x
    por_i = collections.defaultdict(list)
    for x in pool:
        if x["clave"] not in sel:
            por_i[gm[next(i for i in x["ids"] if i in gm)][1]].append(x)
    for l in por_i.values():
        l.sort(key=lambda x: x["clave"])
        rnd.shuffle(l)
    while len(sel) < n and any(por_i.values()):
        for k in sorted(por_i):
            if por_i[k] and len(sel) < n:
                x = por_i[k].pop()
                sel[x["clave"]] = x
    return list(sel.values())


def exportar(a):
    cache = cache_leer()
    afs, _ = seleccionar(True)
    g = grupo_de(afs, a, cache)
    miembros = collections.defaultdict(list)
    for i, gr in g.items():
        miembros[gr].append(i)
    carpeta = carpeta_de(a)
    os.makedirs(carpeta, exist_ok=True)
    cf = [
        "grupo",
        "n_miembros",
        "fase",
        "modelo",
        "vale",
        "tipo",
        "ambito",
        "comprobable",
        "nucleo",
        "motivo",
        "coste_usd",
        "autor",
        "creado_en",
    ]
    n_g = n_m = 0
    with (
        open(
            f"{carpeta}/veredicto_grupo.csv", "w", encoding="utf-8", newline=""
        ) as fg,
        open(
            f"{carpeta}/validacion.csv", "w", encoding="utf-8", newline=""
        ) as fv,
    ):
        wg, wv = (
            csv.DictWriter(fg, cf),
            csv.DictWriter(fv, ["afirmacion_id"] + cf),
        )
        wg.writeheader()
        wv.writeheader()
        for (fase, clave), x in cache.items():
            r = x["res"]
            if (
                fase in ("ficha", "ficha2")
                or "_error" in r
                or clave not in miembros
            ):
                continue
            fila = {
                "grupo": clave,
                "n_miembros": len(miembros[clave]),
                "fase": fase,
                "modelo": x["modelo"],
                "vale": int(bool(r.get("vale"))),
                "tipo": r.get("tipo"),
                "ambito": r.get("ambito"),
                "comprobable": int(bool(r.get("comprobable"))),
                "nucleo": r.get("nucleo"),
                "motivo": r.get("motivo"),
                "coste_usd": round(x["coste"], 6),
                "autor": x["autor"],
                "creado_en": x.get("fecha", ""),
            }
            wg.writerow(fila)
            n_g += 1
            for i in miembros[clave]:
                wv.writerow({"afirmacion_id": i, **fila})
                n_m += 1
    nf = 0
    with open(f"{carpeta}/ficha.csv", "w", encoding="utf-8", newline="") as ff:
        w = csv.writer(ff)
        w.writerow(
            [
                "afirmacion_id",
                "grupo_ficha",
                "variable",
                "ambito",
                "valor_num",
                "unidad",
                "periodo",
                "autor",
            ]
        )
        por_th = collections.defaultdict(list)
        for x in afs:
            por_th[x["th"]].append(x["id"])
        for (fase, clave), x in cache.items():
            # (ficha2: ver clave_ficha)
            if fase == "ficha" and x["res"].get("tiene_valor"):
                r = x["res"]
                for i in por_th.get(clave, []):
                    w.writerow(
                        [
                            i,
                            clave_ficha(r),
                            r["variable"],
                            r["ambito"],
                            r["valor_num"],
                            r["unidad"],
                            r["periodo"],
                            x["autor"],
                        ]
                    )
                    nf += 1
    print(
        f"{n_g} veredictos de grupo · {n_m} filas por afirmación · {nf} "
        f"fichas → {carpeta}/"
    )


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--fase", choices=["ficha", "ficha2", "haiku", "sonnet"])
    ap.add_argument(
        "--grupos",
        choices=["texto", "tabla", "ficha", "ficha2"],
        default="texto",
    )
    ap.add_argument("--grupos-csv")
    ap.add_argument("--estimar", action="store_true")
    ap.add_argument("--exportar", action="store_true")
    ap.add_argument("--muestra", type=int)
    ap.add_argument("--max", type=int)
    ap.add_argument(
        "--piloto",
        type=int,
        help="solo con --fase ficha: N textos de datos pendientes con "
        "indicador, con los grupos grandes a propósito",
    )
    ap.add_argument("--tope", type=float)
    ap.add_argument("--dir")
    ap.add_argument("--con-cortadas", action="store_true")
    ap.add_argument("--p-valida", type=float, default=0.60)
    a = ap.parse_args()
    if a.exportar:
        return exportar(a)
    if not a.fase:
        sys.exit("Indica --fase ficha|haiku|sonnet (o --exportar)")
    modelo = MODELOS[a.fase]
    SIS, ESQ = SIS_LOTE, ESQ_LOTE
    if a.fase == "ficha":
        SIS, ESQ = SIS_FICHA, ESQ_FICHA
    elif a.fase == "ficha2":
        SIS, ESQ = sis_ficha2()
    sis_tok = tokens(SIS)
    pend, cuenta, grupos, afs = preparar(a)

    if a.estimar:
        muestra_ctx = (
            random.Random(1).sample(pend, min(300, len(pend))) if pend else []
        )
        if a.fase not in ("ficha", "ficha2"):
            poner_contexto(muestra_ctx)
        tok = sum(tokens(bloque(x, a.fase)) for x in muestra_ctx) / max(
            1, len(muestra_ctx)
        )
        r = estimar_coste(len(pend), tok, a.fase, sis_tok)
        print(
            f"Fase {a.fase} ({modelo}) · agrupación: "
            f"{cuenta.get('modo_agrupacion', 'texto')}"
        )
        for k, v in cuenta.items():
            print(f"  {k}: {v}")
        print(
            f"  POR PAGAR: {r['n']} ítems · {r['peticiones']} peticiones · "
            f"~{r['ent_tok']:,} tok entrada · ~{r['out_tok']:,} salida "
            "· "
            f"~{r['usd']:.2f} USD (lote) · {r['usd'] / max(1, r['n']):.5f} "
            "USD/ítem"
        )
        if grupos and a.fase not in ("ficha", "ficha2"):
            n_datos = sum(x["n_miembros"] for x in pend)
            r2 = estimar_coste(n_datos, tok, a.fase, sis_tok)
            print(
                f"  Por DATO (sin agrupar) serían {n_datos} ítems · "
                f"~{r2['usd']:.2f} USD  →  por GRUPO ahorra "
                f"~{r2['usd'] - r['usd']:.2f} USD "
                f"({100 * (1 - r['usd'] / max(r2['usd'], 1e-9)):.0f} %)"
            )
        return

    carpeta = carpeta_de(a)
    os.makedirs(carpeta, exist_ok=True)
    f_id, f_pet = (
        f"{carpeta}/{a.fase}_lote.id",
        f"{carpeta}/{a.fase}_peticiones.json",
    )
    f_res = f"{carpeta}/resultados_{a.fase}.jsonl"
    if not os.environ.get("ANTHROPIC_API_KEY") or os.environ[
        "ANTHROPIC_API_KEY"
    ].startswith("sin-clave"):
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

    if os.path.exists(f_id):
        bid = open(f_id).read().strip()
        grupos_p = json.load(open(f_pet))
        print("retomo lote", bid, flush=True)
    else:
        if not pend:
            print("Nada nuevo: todo en caché.")
            return
        if a.fase not in ("ficha", "ficha2"):
            poner_contexto(pend)
        tok = sum(tokens(bloque(x, a.fase)) for x in pend) / len(pend)
        r = estimar_coste(len(pend), tok, a.fase, sis_tok)
        print(
            f"Por pagar: {len(pend)} ítems · previsto {r['usd']:.2f} USD "
            f"({a.fase}, lote)",
            flush=True,
        )
        if a.tope is not None and r["usd"] > a.tope:
            sys.exit(
                f"ABORTADO: previsto {r['usd']:.2f} USD > tope {a.tope:.2f} "
                "USD. No se ha enviado nada. Usa --muestra o --max."
            )
        grupos_p = {
            f"g{i:05d}": [
                {"clave": x["clave"], "id": x["id"], "ids": x["ids"]}
                for x in pend[i : i + TAM]
            ]
            for i in range(0, len(pend), TAM)
        }
        por_id = {x["id"]: x for x in pend}
        reqs = [
            Request(
                custom_id=k,
                params=MessageCreateParamsNonStreaming(
                    model=modelo,
                    max_tokens=32000,
                    system=[
                        {
                            "type": "text",
                            "text": SIS,
                            "cache_control": {"type": "ephemeral"},
                        }
                    ],
                    messages=[
                        {
                            "role": "user",
                            "content": "\n".join(
                                bloque(por_id[g["id"]], a.fase) for g in grp
                            ),
                        }
                    ],
                    output_config={
                        "effort": "low",
                        "format": {"type": "json_schema", "schema": ESQ},
                    },
                ),
            )
            for k, grp in grupos_p.items()
        ]
        json.dump(grupos_p, open(f_pet, "w"), ensure_ascii=False)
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
    total, n_ok, n_falta = 0.0, 0, 0
    hoy = datetime.datetime.now().isoformat(timespec="seconds")
    with (
        open(CACHE, "a", encoding="utf-8") as fc,
        open(f_res, "a", encoding="utf-8") as fr,
    ):
        for rr in client.messages.batches.results(bid):
            grp = grupos_p[rr.custom_id]
            if rr.result.type != "succeeded":
                n_falta += len(grp)
                continue
            m = rr.result.message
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
                    n_falta += 1
                    continue
                fila = {
                    "fase": a.fase,
                    "clave": g["clave"],
                    "id": g["id"],
                    "ids": g["ids"],
                    "n_miembros": len(g["ids"]),
                    "modelo": modelo,
                    "version": VERSION,
                    "fecha": hoy,
                    "coste": c / len(grp),
                    "res": {k: v for k, v in x.items() if k != "id"},
                    "autor": f"asistente:claude ({modelo}, lote)",
                }
                fc.write(json.dumps(fila, ensure_ascii=False) + "\n")
                fr.write(json.dumps(fila, ensure_ascii=False) + "\n")
                n_ok += 1
    os.replace(f_id, f_id + ".hecho")
    print(
        f"TOTAL {total:.4f} USD · {n_ok} veredictos · {n_falta} sin "
        f"veredicto (relanza para repetirlos) → {f_res}",
        flush=True,
    )


if __name__ == "__main__":
    main()
