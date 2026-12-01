"""Clasificar las afirmaciones de HECHOS con la API de Anthropic: piloto
«experto una vez, Haiku aplica la guía» (2026-11-10; pedido del usuario; método
y decisiones: notas/plan_hechos.md y notas/plan_api.md).

Ejecutar con .venv/bin/python -I, y con gasto solo mediante
procesos/90_mantener/api_lanzar.sh procesos/30_analizar/api_clasificar.py ...
--tope X (--estimar, --construir, --revisar y --fase comparar no usan red ni
clave). Todo lo que sale es candidato asistente:claude, sin verificar; no toca
la base (solo lectura) ni la web.

Fases: --fase diseno   UNA petición a Claude Fable 5.2 sobre ~80 frases
(diseno_ids.json; no lote, streaming, thinking siempre activo, effort medium,
max_tokens 48000, fallbacks por defecto): crítica de las reglas actuales,
taxonomía cerrada, guía de decisión (prompt de sistema para Haiku) y la etiqueta
de cada frase de la muestra. Escribe modelo/afirmaciones/guia_clasificacion.md
(la guía; se puede editar a mano antes de la fase haiku) <dir>/referencia.jsonl,
taxonomia.json, diseno_respuesta.json (con usage y coste real) --fase haiku
Haiku 5.5 en lote (Message Batches, 20 por petición, guía en caché) sobre las
~300 frases, con la guía como sistema. Al terminar compara con Fable
(informe_haiku.md, matriz_confusion.csv, desacuerdos.csv). --fase comparar solo
la comparación (sin red), con lo que haya en <dir>. --revisar       sin red:
<dir>/revision_50.csv con 50 frases para revisión humana (columna «revision»
vacía).

Muestra (~300): estratificada por tipo/estado/motivo del triaje + casos
difíciles buscados por patrón (bromas, anécdotas, hipótesis, ejemplos, citas de
otros, deporte y cuñas sin marcar), repartida entre programas. Se fija en
<dir>/muestra.json con todo (frase, contexto ±15 s, estrato) al primera vez;
--ids F reutiliza otra (F = muestra.json, o lista de ids/un resultados.jsonl), y
volver a ejecutar con el mismo --dir reutiliza la que hay.

Opciones: --dir · --estimar · --construir (escribe la petición sin enviarla) ·
--contar (con clave: count_tokens exacto) · --tope USD (obligatorio; aborta
ANTES de enviar si el PEOR CASO, con max_tokens, lo supera) · --n N (tamaño de
muestra objetivo, 300) · --max-salida N (Fable, 48000). Precios ($/M): Fable
8/40 (el razonamiento cuenta como salida), Haiku 0,10/0,50, lote -50 %."""

import argparse, collections, csv, datetime, hashlib, json, os, random, re
import sqlite3, sys, time

# con -I no se añade solo
sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
# poner_contexto, tokens (no importa anthropic al cargar)
import api_validar as V


def _anthropic():
    """El módulo anthropic, solo si hay clave (la pone
    procesos/90_mantener/api_lanzar.sh; nunca se lee el archivo de claves)."""
    k = os.environ.get("ANTHROPIC_API_KEY", "")
    if not k or k.startswith("sin-clave"):
        sys.exit(
            "Falta ANTHROPIC_API_KEY: lanza con "
            "procesos/90_mantener/api_lanzar.sh"
        )
    import anthropic

    return anthropic


DB = "data/realidad.sqlite"
GUIA = "modelo/afirmaciones/guia_clasificacion.md"
FABLE, HAIKU, SONNET = (
    "claude-fable-5-2",
    "claude-haiku-5-5",
    "claude-sonnet-5-5",
)
PRECIO = {FABLE: (8.0, 40.0), HAIKU: (0.10, 0.50), SONNET: (2.0, 10.0)}
MODELO = {"haiku": HAIKU, "sonnet": SONNET}
CORPUS = 26000  # textos a clasificar en el corpus (proyección de coste)
TAM = 20
SEMILLA = 20261110
EXTRACTO_PALABRAS = 90
# medido con Fable el 2026-11-10 (409.000 caracteres = 209.147 fichas);
# api_validar usaba 3,3
CHARS_TOKEN = 1.9
N_DISENO = 80
MAX_SALIDA = 48000
MAX_HAIKU = 4000


def tok(t):
    return int(len(t) / CHARS_TOKEN) + 1


BETA_FALLBACK = "server-side-fallback-2026-07-01"

TAXONOMIA_INICIAL = [
    (
        "dato_verificable",
        "Dato verificable de interés público: cifra o hecho sobre España o "
        "sus territorios que un organismo oficial publica o podría "
        "publicar.",
    ),
    (
        "cita_dato_organismo",
        "Cita de un dato atribuido a un organismo, informe o estudio "
        "(«según el INE…», «el Banco de España dice…»).",
    ),
    (
        "anecdota_ejemplo",
        "Anécdota o ejemplo personal, caso particular o cifra ilustrativa "
        "que no pretende describir la realidad.",
    ),
    (
        "hipotesis",
        "Hipótesis, condicional o supuesto («si tuviera 100.000 euros…», "
        "«imagínate que…»).",
    ),
    ("broma_ironia", "Broma, ironía o exageración retórica con cifra."),
    (
        "cita_de_otro",
        "Se cita lo que dijo otra persona o lo que dice una tercera parte, "
        "sin que el hablante lo haga suyo.",
    ),
    ("deporte", "Deporte o espectáculo."),
    (
        "publicidad",
        "Publicidad o cuña (anuncios, ofertas, llamadas a comprar).",
    ),
    ("prediccion", "Predicción o previsión sobre el futuro."),
    ("propuesta_promesa", "Propuesta, promesa o compromiso de actuación."),
    (
        "opinion_con_cifra",
        "Opinión, valoración o mensaje político que incluye una cifra.",
    ),
    ("otro_pais", "Dato sobre otro país o ámbito internacional."),
    (
        "sin_afirmacion",
        "Frase mal cortada, ruido de transcripción o sin contenido afirmativo.",
    ),
    ("otro", "Nada de lo anterior."),
]

# ---------- muestra ----------
CUOTAS = [  # (estrato, n)
    ("dato_pendiente", 36),
    ("sin_indicador", 30),
    ("mal_cortada", 14),
    ("sin_magnitud", 20),
    ("sin_unidad_contrastable", 12),
    ("otro_pais", 14),
    ("cuna", 12),
    ("deporte", 12),
    ("encuesta", 10),
    ("suceso", 6),
    ("dato_contrastado", 10),
    ("prediccion", 28),
    ("mensaje", 32),
    ("propuesta", 14),
]
DIFICILES = [  # (estrato, regex sobre la frase, n)
    (
        "dificil_broma",
        r"\b(ja ?ja|jaja|broma|iron[íi]a|de co[ñn]a|chiste|menudo|qu[ée] "
        r"risa|ni de co[ñn]a|y encima)\b",
        8,
    ),
    (
        "dificil_anecdota",
        r"\b(mi (abuel[oa]|madre|padre|hij[oa]|mujer|marido|vecin[oa]|primo|"
        r"t[íi][oa])|un amigo m[ií]o|cuando yo|yo tenía|me acuerdo|me "
        r"pas[óo]|en mi pueblo|mi barrio|en mis circunstancias)\b",
        8,
    ),
    (
        "dificil_hipotesis",
        r"\b(si tuviera|si tuvi[ée]ramos|supongamos|imag[íi]nate|imaginemos|"
        r"si yo tuviera|suponiendo|en el supuesto|ser[íi]a como si|y "
        r"si)\b",
        8,
    ),
    (
        "dificil_ejemplo",
        r"\b(por ejemplo|pongamos|digamos|pongamos que|un ejemplo|como "
        r"ejemplo)\b",
        8,
    ),
    (
        "dificil_cita_otro",
        r"\b(seg[úu]n (el|la|los|las|un|una|dice)|ha dicho que|dice que|"
        r"afirma que|lo que dice|en palabras de|ha asegurado que)\b",
        8,
    ),
    (
        "dificil_deporte_sin_marcar",
        r"\b(gol|goles|jugador(es)?|entrenador|equipo|campeonato|f[úu]tbol|"
        r"baloncesto|real madrid|bar[çc]a|atl[ée]tico|mundial|temporada|"
        r"clasificaci[óo]n)\b",
        6,
    ),
    (
        "dificil_cuna_sin_marcar",
        r"\b(ll[áa]manos|ll[áa]ma al|visita|oferta|descuento|ahora solo|"
        r"www\.|punto com|\.com|suscr[íi]be|gratis|promoci[óo]n)\b",
        6,
    ),
]
# el del usuario: «No me regales una frase, sino 100.000 euros…»
CASOS_FIJOS = ["afi_bfe722a81c3f9404"]


def estrato_de(tipo, estado, nota):
    nota = (nota or "").lower()
    if tipo == "dato":
        if estado == "pendiente":
            return "dato_pendiente"
        if estado in ("coincide", "no_coincide", "otra_magnitud"):
            return "dato_contrastado"
        if "indicador oficial" in nota:
            return "sin_indicador"
        if "mal cortada" in nota:
            return "mal_cortada"
        if "sin unidad contrastable" in nota:
            return "sin_unidad_contrastable"
        if "sin unidad" in nota:
            return "sin_magnitud"
        if "otro pa" in nota:
            return "otro_pais"
        if "cuña" in nota or "cuña" in nota:
            return "cuna"
        if "deporte" in nota:
            return "deporte"
        if "encuesta" in nota:
            return "encuesta"
        if "suceso" in nota:
            return "suceso"
        return "dato_otro"
    return {
        "prediccion": "prediccion",
        "mensaje": "mensaje",
        "propuesta": "propuesta",
    }.get(tipo, "otro_tipo")


def recortar(t, n=EXTRACTO_PALABRAS):
    p = t.split()
    return t if len(p) <= n else " ".join(p[:n]) + " […]"


def candidatas():
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    piezas = {
        f: (tit or "", (pub or "")[:10], can)
        for f, tit, pub, can in con.execute(
            "SELECT fuente_id, titulo, publicado_en, canal_id FROM pieza "
            "WHERE fuente_id IS NOT NULL"
        )
    }
    # 2026-11-13: fuera lo de canales en lengua cooficial (idioma_canal.csv,
    # apartar = 1) que sigue transcrito como «es»: es texto forzado al
    # castellano que la retranscripción por lengua va a sustituir (no se paga
    # dos veces).
    apartar = set()
    try:
        import csv as _csv

        apartar = {
            r["canal"]
            for r in _csv.DictReader(
                open("modelo/transcripcion/idioma_canal.csv", encoding="utf-8")
            )
            if r.get("apartar") == "1"
        }
    except OSError:
        pass
    q = """SELECT a.id, a.origen_id, a.literal, a.tipo, a.estado,
                  a.nota_contraste, a.quien_literal, t.ruta_json, t.fuente_id,
                  substr(a.creado_en, 1, 10), a.cifras, t.idioma
           FROM afirmacion a JOIN transcripcion t
           ON t.id = substr(a.origen_id, 1, instr(a.origen_id, '#') - 1)
           WHERE a.origen_tipo = 'transcripcion' AND a.estado <> 'descartada'"""
    out = []
    for (
        i,
        o,
        lit,
        tipo,
        estado,
        nota,
        quien,
        ruta,
        fid,
        creado,
        cifras,
        idioma,
    ) in con.execute(q):
        tit, fecha, canal = piezas.get(fid, ("", creado, None))
        if canal in apartar and (idioma or "es") == "es":
            continue
        out.append(
            {
                "id": i,
                "origen": o,
                "literal": lit,
                "tipo_actual": tipo,
                "estado_actual": estado,
                "nota_actual": (nota or "")[:160],
                "quien": quien or "?",
                "ruta": ruta,
                "programa": tit[:80],
                "fecha": fecha or creado,
                "estrato": estrato_de(tipo, estado, nota),
                "cifras": cifras or "",
            }
        )
    return out


def repartir(pool, n, rnd, ya):
    """n elementos del pool repartidos entre programas (uno de cada programa
    por vuelta, programas en orden aleatorio)."""
    por = collections.defaultdict(list)
    for x in pool:
        if x["id"] not in ya and len(x["literal"].split()) >= 5:
            por[x["programa"][:30]].append(x)
    for l in por.values():
        l.sort(key=lambda x: x["id"])
        rnd.shuffle(l)
    claves = sorted(por)
    rnd.shuffle(claves)
    sel = []
    while len(sel) < n and any(por.values()):
        for k in claves:
            if por[k] and len(sel) < n:
                sel.append(por[k].pop())
    return sel


def construir_muestra(n_obj):
    rnd = random.Random(SEMILLA)
    todas = candidatas()
    escala = n_obj / 300
    ya, out = set(), []
    por_id = {x["id"]: x for x in todas}
    for i in CASOS_FIJOS:
        if i in por_id:
            x = dict(por_id[i], estrato="dificil_caso_usuario")
            out.append(x)
            ya.add(i)
    por_estrato = collections.defaultdict(list)
    for x in todas:
        por_estrato[x["estrato"]].append(x)
    for e, n in CUOTAS:
        for x in repartir(por_estrato[e], max(1, round(n * escala)), rnd, ya):
            out.append(x)
            ya.add(x["id"])
    bases = [
        x
        for x in todas
        if x["tipo_actual"] in ("dato", "mensaje", "prediccion", "propuesta")
    ]
    for e, rx, n in DIFICILES:
        r = re.compile(rx, re.I)
        pool = [
            x
            for x in bases
            if r.search(x["literal"]) and len(x["literal"].split()) <= 70
        ]
        for x in repartir(pool, max(1, round(n * escala)), rnd, ya):
            out.append(dict(x, estrato=e))
            ya.add(x["id"])
    out.sort(key=lambda x: x["id"])
    return out


def carpeta_de(a):
    return a.dir or f"data/api/clasificar_{datetime.date.today().isoformat()}"


def cargar_muestra(a):
    carpeta = carpeta_de(a)
    mf = f"{carpeta}/muestra.json"
    if a.ids:
        txt = open(a.ids, encoding="utf-8").read().strip()
        if a.ids.endswith(".jsonl"):
            ids = [
                json.loads(l).get("id") for l in txt.splitlines() if l.strip()
            ]
        else:
            d = (
                json.loads(txt)
                if txt[:1] in "[{"
                else [l.strip() for l in txt.splitlines() if l.strip()]
            )
            if isinstance(d, dict):
                d = d.get("muestra", [])
            ids = [x["id"] if isinstance(x, dict) else x for x in d]
        todas = {x["id"]: x for x in candidatas()}
        m = [todas[i] for i in ids if i in todas]
        print(
            f"--ids: {len(m)} de {len(ids)} frases encontradas en la base",
            flush=True,
        )
    elif os.path.exists(mf):
        return json.load(open(mf, encoding="utf-8"))["muestra"]
    else:
        m = construir_muestra(a.n)
    V.poner_contexto(m)
    for i, x in enumerate(m):
        # id corto para el modelo (ahorra tokens de salida)
        x["n"] = f"f{i + 1:03d}"
        x["literal"] = recortar(x["literal"])
        x["contexto"] = recortar(x.get("contexto", x["literal"]), 160)
        x.pop("ruta", None)
        x.pop("origen", None)
    os.makedirs(carpeta, exist_ok=True)
    json.dump(
        {
            "creada": datetime.datetime.now().isoformat(timespec="seconds"),
            "semilla": SEMILLA,
            "estratos": dict(collections.Counter(x["estrato"] for x in m)),
            "muestra": m,
        },
        open(mf, "w", encoding="utf-8"),
        ensure_ascii=False,
        indent=1,
    )
    return m


def bloque(x):
    return (
        f"### {x['n']}\nPrograma: {x['programa']} · {x['fecha']}\nVoz: "
        f"{x['quien']}\n"
        f"FRASE: {x['literal']}\nCONTEXTO (±15 s): {x['contexto']}\n"
    )


# ---------- reglas actuales (resumen para el experto) ----------
def resumen_reglas():
    out = []
    for f, titulo in (
        (
            "tipo.csv",
            "Tipo de afirmación (dato / predicción / mensaje; orden, patrón "
            "regex abreviado y nota)",
        ),
        (
            "no_comprobable.csv",
            "Triaje: por qué un dato se da por no comprobable",
        ),
        (
            "indicadores.csv",
            "Indicadores oficiales con serie (los datos que casan se "
            "contrastan)",
        ),
    ):
        p = f"modelo/afirmaciones/{f}"
        out.append(f"## {titulo}")
        for r in csv.DictReader(open(p, encoding="utf-8")):
            nom = r.get("tipo") or r.get("motivo") or r.get("indicador")
            pat = (r.get("patron") or "")[:140]
            nota = (r.get("nota") or "")[:260]
            out.append(
                f"- [{r.get('orden')}] {nom} · patrón: "
                f"{pat or '(lógica propia)'}{'…' if len(r.get('patron') or '') > 140 else ''} "
                f"· {nota}"
            )
    out.append(
        "## Regla de fondo hoy\nTodo lo que lleva una cifra y no casa con "
        "ningún motivo del triaje se marca «dato» (pendiente si casa "
        "con un "
        "indicador oficial; «no comprobable» si no). La regla no distingue "
        "anécdotas, hipótesis, bromas, ejemplos ni citas de otros."
    )
    return "\n".join(out)


SIS_DISENO = """Eres el experto que diseña, una sola vez, la clasificación de \
afirmaciones de una hemeroteca pública de FUENTES PRIMARIAS sobre política \
española (radio, televisión y pódcast transcritos automáticamente; puede haber \
errores de oído y frases mal cortadas). Las afirmaciones se extraen por reglas \
fijas y hoy cualquier frase con cifra se marca «dato»: la lista de «datos» que \
se intenta contrastar con series oficiales (INE, SEPE, Seguridad Social, BOE, \
Banco de España…) se llena de anécdotas, hipótesis, bromas, ejemplos, citas de \
terceros, deporte y cuñas. Tu clasificación decidirá qué merece contrastarse y \
qué se muestra en la web. Reglas del proyecto: todo es candidato hasta que lo \
verifica una persona; no se trata de juzgar si algo es verdad, sino de QUÉ \
clase de enunciado es y si PODRÍA comprobarse con una fuente oficial.

Recibirás (1) un resumen de las reglas actuales, (2) una taxonomía inicial \
solo como punto de partida y (3) unas 80 frases con su contexto (±15 s), su \
tipo actual y el estrato por el que se eligieron (el estrato indica cómo la \
regla actual la trató; no es una etiqueta correcta, y entre las frases hay \
casos difíciles buscados a propósito).

Entrega, en el JSON del esquema:
(a) critica_reglas: crítica breve y concreta de las reglas actuales (qué falla \
y por qué, con 3-5 ejemplos por id de frase), MÁXIMO 300 palabras.
(b) taxonomia: lista CERRADA de categorías mutuamente excluyentes (MÁXIMO 12), \
con código en snake_case, nombre, definición de una línea, un ejemplo y un \
contraejemplo (cada uno de menos de 12 palabras). Parte de la inicial y \
afínala: fusiona, divide o renombra lo que los datos pidan. Debe distinguir lo \
que merece contraste (dato verificable de interés público) de lo que no.
(c) guia_md: la guía de decisión en Markdown, pensada para usarse TAL CUAL \
como prompt de sistema de un modelo pequeño (Claude Haiku) que clasificará \
miles de frases sin verlas tú. Debe contener: el propósito en dos líneas; la \
lista de códigos con definición; un orden de decisión (qué comprobar primero, \
empates, qué hacer ante la duda); reglas por categoría con contraejemplos \
tomados o adaptados de la muestra; cómo decidir «comprobable_oficial» (true \
solo si existe o podría existir una cifra publicada por un organismo oficial \
español o internacional que permita contrastar la frase; false para anécdotas, \
hipótesis, bromas, opiniones, cifras sin referente o inmedibles); y la \
advertencia de que la transcripción puede tener errores. Máximo 1.200 \
palabras; sin repetir esta petición. No incluyas formato de salida JSON (se \
añade aparte).
(d) etiquetas: UNA por cada frase de la muestra, con el id que se te da \
(f001…), la categoría (código de tu taxonomía), comprobable_oficial \
(true/false) y un motivo de MÁXIMO 12 palabras. Aplica tu propia guía; si \
dudas, elige la categoría más prudente y dilo en el motivo.
Responde solo con el JSON pedido. Los límites de extensión son estrictos y \
razona con brevedad: la petición se corta si se agota el presupuesto de salida \
(el razonamiento cuenta) y entonces no se recibe nada."""


def esquema_diseno():
    return {
        "type": "object",
        "additionalProperties": False,
        "required": ["critica_reglas", "taxonomia", "guia_md", "etiquetas"],
        "properties": {
            "critica_reglas": {"type": "string"},
            "taxonomia": {
                "type": "array",
                "items": {
                    "type": "object",
                    "additionalProperties": False,
                    "required": [
                        "codigo",
                        "nombre",
                        "definicion",
                        "ejemplo",
                        "contraejemplo",
                    ],
                    "properties": {
                        k: {"type": "string"}
                        for k in (
                            "codigo",
                            "nombre",
                            "definicion",
                            "ejemplo",
                            "contraejemplo",
                        )
                    },
                },
            },
            "guia_md": {"type": "string"},
            "etiquetas": {
                "type": "array",
                "items": {
                    "type": "object",
                    "additionalProperties": False,
                    "required": [
                        "id",
                        "categoria",
                        "comprobable_oficial",
                        "motivo",
                    ],
                    "properties": {
                        "id": {"type": "string"},
                        "categoria": {"type": "string"},
                        "comprobable_oficial": {"type": "boolean"},
                        "motivo": {"type": "string"},
                    },
                },
            },
        },
    }


def mensaje_diseno(m):
    ini = "\n".join(f"- {c}: {d}" for c, d in TAXONOMIA_INICIAL)
    fr = "\n".join(
        bloque(x).rstrip()
        + f"\nTIPO ACTUAL: {x['tipo_actual']}/{x['estado_actual']} · "
        f"ESTRATO: {x['estrato']}\n"
        for x in m
    )
    return (
        f"# 1. Reglas actuales\n{resumen_reglas()}\n\n# 2. Taxonomía "
        f"inicial (punto de partida)\n{ini}\n\n"
        f"# 3. Muestra: {len(m)} frases\n{fr}"
    )


def peticion_diseno(m, max_salida=MAX_SALIDA):
    return dict(
        model=FABLE,
        max_tokens=max_salida,
        betas=[BETA_FALLBACK],
        fallbacks="default",
        system=SIS_DISENO,
        messages=[{"role": "user", "content": mensaje_diseno(m)}],
        output_config={
            "effort": "medium",
            "format": {"type": "json_schema", "schema": esquema_diseno()},
        },
    )
    # Sin `thinking` (en Fable va siempre activo; disabled o budget_tokens dan
    # 400) y sin temperature.


def usd(modelo, u, lote=False):
    # modelo desconocido (fallback): se cuenta a precio Fable, por arriba
    pin, pout = PRECIO.get(modelo, PRECIO[FABLE])
    ent = (
        (getattr(u, "input_tokens", 0) or 0)
        + (getattr(u, "cache_creation_input_tokens", 0) or 0) * 1.25
        + (getattr(u, "cache_read_input_tokens", 0) or 0) * 0.1
    )
    return (
        (0.5 if lote else 1)
        * (ent * pin + (getattr(u, "output_tokens", 0) or 0) * pout)
        / 1e6
    )


# ---------- estimación ----------
def submuestra(a, m):
    """Las ~80 frases del diseño: el caso del usuario + una de cada estrato
    por vuelta (los difíciles primero). Se fija en diseno_ids.json."""
    f = f"{carpeta_de(a)}/diseno_ids.json"
    por_n = {x["n"]: x for x in m}
    if os.path.exists(f):
        return [por_n[n] for n in json.load(open(f))["ids"] if n in por_n]
    rnd = random.Random(SEMILLA)
    por = collections.defaultdict(list)
    for x in m:
        por[x["estrato"]].append(x)
    for l in por.values():
        l.sort(key=lambda x: x["n"])
        rnd.shuffle(l)
    claves = sorted(por, key=lambda e: (not e.startswith("dificil"), e))
    sel = list(por.get("dificil_caso_usuario", []))[:1]
    while len(sel) < N_DISENO and any(por.values()):
        for e in claves:
            if por[e] and len(sel) < N_DISENO and por[e][-1] not in sel:
                sel.append(por[e].pop())
            elif por[e] and por[e][-1] in sel:
                por[e].pop()
    sel.sort(key=lambda x: x["n"])
    json.dump(
        {
            "creada": datetime.datetime.now().isoformat(timespec="seconds"),
            "ids": [x["n"] for x in sel],
            "estratos": dict(collections.Counter(x["estrato"] for x in sel)),
        },
        open(f, "w"),
        ensure_ascii=False,
        indent=1,
    )
    return sel


def peor_caso(ent, max_salida, modelo=FABLE, lote=False):
    pin, pout = PRECIO[modelo]
    return (0.5 if lote else 1) * (ent * pin + max_salida * pout) / 1e6


def ent_diseno(s):
    p = peticion_diseno(s)
    return (
        tok(p["system"])
        + tok(p["messages"][0]["content"])
        + tok(json.dumps(esquema_diseno()))
    )


def estimar(a, m):
    carpeta = carpeta_de(a)
    s = submuestra(a, m)
    ent = ent_diseno(s)
    # etiquetas + taxonomía + crítica + guía (con los límites del prompt)
    base_out = len(s) * 45 + 700 + 700 + 2200
    print(
        f"Muestra completa: {len(m)} frases (muestra.json). Diseño: "
        f"{len(s)} frases (diseno_ids.json): "
        + ", ".join(
            f"{k} {v}"
            for k, v in sorted(
                collections.Counter(x['estrato'] for x in s).items()
            )
        )
    )
    print(
        "\nFASE diseno (Fable 5.2, 1 petición, effort medium): entrada "
        f"~{ent:,} fichas (a {CHARS_TOKEN} car/ficha; --contar da la "
        "real)"
    )
    for nombre, pens in (("bajo", 6000), ("medio", 15000), ("alto", 30000)):
        out = min(a.max_salida, base_out + pens)
        print(
            f"  razonamiento {nombre}: salida ~{out:,} → "
            f"~{(ent * 8 + out * 40) / 1e6:.2f} USD"
        )
    pc = peor_caso(ent, a.max_salida)
    print(
        f"  PEOR CASO (max_tokens {a.max_salida:,}, lo que compara --tope): "
        f"{pc:.2f} USD"
    )
    guia = (
        tok(open(GUIA, encoding="utf-8").read())
        if os.path.exists(GUIA)
        else 2200
    )
    n = len(m)
    pet = -(-n // TAM)
    ent_h = (
        n * tok(bloque(m[0])) + pet * 60 + guia * 1.25 + guia * 0.1 * (pet - 1)
    )
    ch = 0.5 * (ent_h * 0.10 + n * 45 * 0.50) / 1e6
    print(
        f"\nFASE haiku ({n} frases, lote, {pet} peticiones): entrada "
        f"~{int(ent_h):,}, salida ~{n * 45:,} → ~{ch:.3f} USD; "
        f"PEOR CASO (max_tokens {MAX_HAIKU} por petición): "
        f"{peor_caso(ent_h, pet * MAX_HAIKU, HAIKU, True):.3f} USD"
    )
    print(
        f"\nTotal piloto: ~{peor_caso(ent, 25000) + ch:.2f} USD esperado; "
        "peor caso "
        f"{pc + peor_caso(ent_h, pet * MAX_HAIKU, HAIKU, True):.2f} USD"
    )


def contar(a, m):
    s = submuestra(a, m)
    anthropic = _anthropic()

    p = peticion_diseno(s, a.max_salida)
    r = anthropic.Anthropic().messages.count_tokens(
        model=FABLE, system=p["system"], messages=p["messages"]
    )
    # count_tokens no cuenta el esquema de salida: se suma estimado
    ent = r.input_tokens + tok(json.dumps(esquema_diseno()))
    print(
        f"Fichas de entrada REALES (count_tokens): {r.input_tokens:,} "
        f"(+~{tok(json.dumps(esquema_diseno())):,} del esquema) · "
        f"estimadas por caracteres: {ent_diseno(s):,}"
    )
    print(
        f"PEOR CASO Fable (max_tokens {a.max_salida:,}): "
        f"{peor_caso(ent, a.max_salida):.2f} USD  ← usa --tope con este "
        "valor o mayor"
    )


# ---------- fases ----------
def fase_diseno(a, m):
    carpeta = carpeta_de(a)
    m_total, m = m, submuestra(a, m)
    p = peticion_diseno(m, a.max_salida)
    if a.construir:
        d = {k: v for k, v in p.items() if k != "messages"}
        d["messages"] = [
            {
                "role": "user",
                "content": p["messages"][0]["content"][:600] + " […]",
            }
        ]
        json.dump(
            d,
            open(
                f"{carpeta}/peticion_diseno_ejemplo.json", "w", encoding="utf-8"
            ),
            ensure_ascii=False,
            indent=1,
        )
        open(
            f"{carpeta}/peticion_diseno_mensaje.txt", "w", encoding="utf-8"
        ).write(p["messages"][0]["content"])
        print(
            "Petición construida (no enviada): "
            f"{carpeta}/peticion_diseno_ejemplo.json ({len(m)} frases; "
            f"{len(p['messages'][0]['content']):,} caracteres)"
        )
        return
    ent = ent_diseno(m)
    pc = peor_caso(ent, a.max_salida)
    print(
        f"Fable: {len(m)} frases · ~{ent:,} fichas de entrada · PEOR CASO "
        f"{pc:.2f} USD (max_tokens {a.max_salida:,})",
        flush=True,
    )
    # el tope compara con el peor caso, no con la media
    if a.tope is None or pc > a.tope:
        sys.exit(
            f"ABORTADO: peor caso {pc:.2f} USD > tope {a.tope} USD (o falta "
            "--tope). No se ha enviado nada. Sube --tope o baja "
            "--max-salida."
        )
    anthropic = _anthropic()

    client = anthropic.Anthropic(max_retries=3, timeout=3600)
    with client.beta.messages.stream(**p) as s:
        msg = s.get_final_message()
    u = msg.usage
    coste = usd(msg.model, u)
    txt = "".join(b.text for b in msg.content if b.type == "text")
    crudo = {
        "modelo_pedido": FABLE,
        "modelo_respondido": msg.model,
        "stop_reason": msg.stop_reason,
        "usage": u.model_dump(),
        "output_tokens_details": getattr(u, "output_tokens_details", None)
        and u.output_tokens_details.model_dump(),
        "coste_usd": round(coste, 4),
        "fecha": datetime.datetime.now().isoformat(timespec="seconds"),
    }
    json.dump(
        crudo,
        open(f"{carpeta}/diseno_respuesta.json", "w", encoding="utf-8"),
        ensure_ascii=False,
        indent=1,
    )
    print(
        f"Respuesta: modelo {msg.model} · stop {msg.stop_reason} · entrada "
        f"{u.input_tokens:,} · salida {u.output_tokens:,} · "
        f"detalle de salida {crudo['output_tokens_details']} · COSTE "
        f"{coste:.4f} USD",
        flush=True,
    )
    if msg.stop_reason == "refusal":  # siempre antes de leer el contenido
        sys.exit(
            "Fable se ha negado (refusal) y el fallback no respondió; nada "
            "que guardar. Ver diseno_respuesta.json."
        )
    open(f"{carpeta}/diseno_texto.json", "w", encoding="utf-8").write(txt)
    if msg.stop_reason == "max_tokens":
        sys.exit(
            "Cortado por max_tokens (detalle de salida en "
            "diseno_respuesta.json: razonamiento frente a texto; texto "
            f"recibido: {len(txt)} caracteres)."
        )
    try:
        d = json.loads(txt)
    except ValueError:
        sys.exit(
            "La respuesta no es JSON válido; guardada en "
            f"{carpeta}/diseno_texto.json"
        )
    guardar_diseno(a, m, d, msg.model, coste)


def guardar_diseno(a, m, d, modelo, coste):
    carpeta = carpeta_de(a)
    cods = [t["codigo"] for t in d["taxonomia"]]
    json.dump(
        d["taxonomia"],
        open(f"{carpeta}/taxonomia.json", "w", encoding="utf-8"),
        ensure_ascii=False,
        indent=1,
    )
    open(f"{carpeta}/critica_reglas.md", "w", encoding="utf-8").write(
        d["critica_reglas"] + "\n"
    )
    hoy = datetime.date.today().isoformat()
    cab = (
        "<!-- Guía de clasificación de afirmaciones de HECHOS. Autor: "
        f"asistente:claude ({modelo}), generada el {hoy}, sin "
        "verificar. "
        "Es el prompt de sistema de la fase haiku de "
        "procesos/30_analizar/api_clasificar.py; se puede editar a "
        f"mano. Códigos: {', '.join(cods)} -->\n"
    )
    open(GUIA, "w", encoding="utf-8").write(cab + d["guia_md"].strip() + "\n")
    por_n = {x["n"]: x for x in m}
    malos, vistos = [], set()
    with open(f"{carpeta}/referencia.jsonl", "w", encoding="utf-8") as f:
        for e in d["etiquetas"]:
            x = por_n.get(e["id"])
            if not x or e["categoria"] not in cods:
                malos.append(e["id"])
                continue
            vistos.add(e["id"])
            f.write(
                json.dumps(
                    {
                        "n": e["id"],
                        "id": x["id"],
                        "categoria": e["categoria"],
                        "comprobable_oficial": e["comprobable_oficial"],
                        "motivo": e["motivo"],
                        "estrato": x["estrato"],
                        "tipo_actual": x["tipo_actual"],
                        "estado_actual": x["estado_actual"],
                        "modelo": modelo,
                        "autor": f"asistente:claude ({modelo})",
                        "fecha": hoy,
                        "coste_total_diseno_usd": round(coste, 4),
                    },
                    ensure_ascii=False,
                )
                + "\n"
            )
    falta = [x["n"] for x in m if x["n"] not in vistos]
    print(
        f"Guardado: {GUIA} · {carpeta}/referencia.jsonl ({len(vistos)} "
        f"etiquetas) · taxonomía de {len(cods)} categorías: "
        f"{', '.join(cods)}"
    )
    if malos or falta:
        print(
            f"AVISO: {len(malos)} etiquetas con id o categoría inválidos "
            f"{malos[:8]}; {len(falta)} frases sin etiqueta {falta[:8]}"
        )


def leer_guia(v="v1"):
    t = open(
        GUIA if v == "v1" else GUIA.replace(".md", f"_{v}.md"), encoding="utf-8"
    ).read()
    return re.sub(r"^<!--.*?-->\n", "", t, flags=re.S)


SIS_HAIKU_COLA = (
    "\n\n---\nRecibirás frases con su contexto, cada una con un id (f001…). "
    "Clasifica CADA una con la guía anterior. "
    "Responde solo con el JSON pedido: un resultado por id, en el mismo "
    "orden, sin saltarte ninguno; motivo en una línea (máx. 25 "
    "palabras)."
)


def esquema_haiku(cods):
    return {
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
                        "categoria",
                        "comprobable_oficial",
                        "motivo",
                    ],
                    "properties": {
                        "id": {"type": "string"},
                        "categoria": {"type": "string", "enum": cods},
                        "comprobable_oficial": {"type": "boolean"},
                        "motivo": {"type": "string"},
                    },
                },
            }
        },
    }


def variante(a):
    """Nombre de la variante = modelo[_fewshotN]; da los archivos
    resultados_<variante>.jsonl y <variante>_lote.id."""
    return (
        a.modelo
        + (f"_fewshot{a.fewshot}" if a.fewshot else "")
        + ("" if a.guia == "v1" else f"_{a.guia}")
        + ("_ctx8" if a.ctx == 8 else "")
    )


def usuario():
    """Etiquetas del usuario (vale la última línea de cada n)."""
    f = f"{DIR_FIJO}/revision_usuario.jsonl"
    return {r["n"]: r for r in jl(f)} if os.path.exists(f) else {}


def ejemplos_fewshot(a, m):
    """N ejemplos resueltos de las etiquetas de Fable en las 80 del diseño,
    SIN las revisadas por el usuario (esas miden). Prioridad: estratos
    difíciles y categorías donde Haiku falló (deporte/anécdota,
    dato_no_oficial/dato_verificable, hipotesis_broma/sin_afirmacion);
    reparto por categoría (una por vuelta)."""
    carpeta = carpeta_de(a)
    ref = {r["n"]: r for r in jl(f"{carpeta}/referencia.jsonl")}
    fuera = set(usuario())
    por_n = {x["n"]: x for x in m}
    debil = {
        "deporte_espectaculo",
        "anecdota_curiosidad",
        "dato_no_oficial",
        "dato_verificable",
        "hipotesis_broma",
        "sin_afirmacion",
    }
    por = collections.defaultdict(list)
    for n, r in ref.items():
        if n in fuera or n not in por_n:
            continue
        sc = (2 if por_n[n]["estrato"].startswith("dificil") else 0) + (
            2 if r["categoria"] in debil else 0
        )
        por[r["categoria"]].append((-sc, n))
    for l in por.values():
        l.sort()
    cats = sorted(por, key=lambda c: (c not in debil, c))
    sel = []
    while len(sel) < a.fewshot and any(por.values()):
        for c in cats:
            if por[c] and len(sel) < a.fewshot:
                sel.append(por[c].pop(0)[1])
    return sorted(sel), ref, por_n


def texto_fewshot(a, m):
    sel, ref, por_n = ejemplos_fewshot(a, m)
    L = [
        "\n\n---\n## Ejemplos resueltos (etiquetados por el experto; úsalos "
        "como referencia, no los repitas)\n"
    ]
    for n in sel:
        r, x = ref[n], por_n[n]
        L.append(
            f"- «{recortar(x['literal'], 40)}» → categoria: "
            f"{r['categoria']}; comprobable_oficial: "
            f"{str(r['comprobable_oficial']).lower()}; motivo: "
            f"{r['motivo']}"
        )
    return "\n".join(L), sel


# ---------- regla regla:comprobable-cifra-v1 ----------
PAL_NUM = re.compile(
    r"\b(cero|dos|tres|cuatro|cinco|seis|siete|ocho|nueve|diez|once|doce|"
    r"trece|catorce|quince|diecis[ée]is|diecisiete|dieciocho|"
    r"diecinueve|"
    r"veinte|veinti\w+|treinta|cuarenta|cincuenta|sesenta|setenta|ochenta|"
    r"noventa|cien|cientos?|doscientos|trescientos|cuatrocientos|"
    r"quinientos|seiscientos|"
    r"setecientos|ochocientos|novecientos|mil|miles|mill[óo]n|millones|"
    r"millardos?|docenas?|mitad|tercio|doble|triple|por ciento|"
    r"porcentaje)\b",
    re.I,
)


def tiene_cifra(t):
    """True si el texto lleva un número (dígitos o cifra escrita en
    palabras; «un/una» son artículos y los años sueltos no cuentan)."""
    # un año suelto no es una magnitud
    sin_anios = re.sub(r"\b(19|20)\d{2}\b", " ", t)
    return bool(re.search(r"\d", sin_anios) or PAL_NUM.search(t))


def comprobable_cifra(texto, comprobable):
    """regla:comprobable-cifra-v1 (2026-11-10): comprobable_oficial=true sin
    ningún número en el texto/núcleo → «dudoso»."""
    if not comprobable:
        return "no"
    return "si" if tiene_cifra(texto) else "dudoso"


def con_contexto8(m):
    """Copia de las frases con el contexto ±8 s recortado a ~300 caracteres
    (150 por lado), igual que en la extracción."""
    info = {x["id"]: x for x in candidatas() if x["id"] in {y["id"] for y in m}}
    out = []
    for x in m:
        y = dict(x)
        c = info.get(x["id"])
        try:
            segs = json.load(open(c["ruta"], encoding="utf-8")).get(
                "segmentos", []
            )
            ini, fin = (int(v) for v in c["origen"].split("#")[1].split("-"))
            t0, t1 = segs[ini]["inicio"], segs[min(fin, len(segs) - 1)]["fin"]
            ant = " ".join(
                g["texto"].strip()
                for k, g in enumerate(segs)
                if k < ini and g["fin"] >= t0 - 8
            )[-150:]
            des = " ".join(
                g["texto"].strip()
                for k, g in enumerate(segs)
                if k > fin and g["inicio"] <= t1 + 8
            )[:150]
            y["contexto"] = f"{ant} […] {des}"
        except (OSError, ValueError, IndexError, KeyError, TypeError):
            y["contexto"] = x["literal"]
        out.append(y)
    return out


def fase_haiku(a, m):
    carpeta = carpeta_de(a)
    var = variante(a)
    modelo = MODELO[a.modelo]
    if a.sobre == "diseno":
        m = submuestra(a, m)
    if a.sobre == "politica":
        m = muestra_politica(a)
        var = "pol_" + var
    if a.sobre == "ejemplo7":
        m = muestra_ejemplo7(a)
        var = "ej7_" + var
    if a.ctx == 8:
        m = con_contexto8(m)
    if not os.path.exists(GUIA) or not os.path.exists(
        f"{carpeta}/taxonomia.json"
    ):
        sys.exit(
            "Falta la guía o la taxonomía: ejecuta antes --fase diseno (o "
            "deja la guía en modelo/afirmaciones y taxonomia.json en el "
            "dir)."
        )
    cods = [
        t["codigo"]
        for t in json.load(open(f"{carpeta}/taxonomia.json", encoding="utf-8"))
    ]
    SIS = leer_guia(a.guia)
    ejem = []
    if a.fewshot:
        t, ejem = texto_fewshot(a, m)
        SIS += t
        json.dump(ejem, open(f"{carpeta}/{var}_ejemplos.json", "w"))
        # se etiquetan todas; los ejemplos se excluyen luego de la
        # medida frente a Fable
        m = [x for x in m]
    SIS += SIS_HAIKU_COLA
    ESQ = esquema_haiku(cods)
    f_id, f_pet, f_res = (
        f"{carpeta}/{var}_lote.id",
        f"{carpeta}/{var}_peticiones.json",
        f"{carpeta}/resultados_{var}.jsonl",
    )
    if os.path.exists(f_res) and not os.path.exists(f_id):
        sys.exit(
            f"Ya existe {f_res}: no se repite (bórralo a mano si quieres "
            "rehacerlo)."
        )
    lotes = {f"h{i // TAM:03d}": m[i : i + TAM] for i in range(0, len(m), TAM)}
    ent = (
        sum(tok(bloque(x)) for x in m)
        + len(lotes) * 80
        + tok(SIS) * 1.25
        + tok(SIS) * 0.1 * (len(lotes) - 1)
    )
    pin, pout = PRECIO[modelo]
    previsto = 0.5 * (ent * pin + len(m) * 55 * pout) / 1e6
    pc = peor_caso(ent, len(lotes) * MAX_HAIKU, modelo, True)
    if not os.path.exists(f_id):
        print(
            f"{var} ({modelo}): {len(m)} frases · {len(lotes)} peticiones · "
            f"previsto {previsto:.3f} USD · PEOR CASO {pc:.3f} USD "
            "(lote)",
            flush=True,
        )
        if a.tope is None or pc > a.tope:  # el tope compara con el peor caso
            sys.exit(
                f"ABORTADO: peor caso {pc:.3f} USD > tope {a.tope} USD (o "
                "falta --tope). No se ha enviado nada."
            )
    anthropic = _anthropic()
    from anthropic.types.message_create_params import (
        MessageCreateParamsNonStreaming,
    )
    from anthropic.types.messages.batch_create_params import Request

    client = anthropic.Anthropic(max_retries=6)
    if os.path.exists(f_id):
        bid = open(f_id).read().strip()
        print("retomo lote", bid, flush=True)
    else:
        reqs = [
            Request(
                custom_id=k,
                params=MessageCreateParamsNonStreaming(
                    model=modelo,
                    max_tokens=MAX_HAIKU,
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
                            "content": "\n".join(bloque(x) for x in g),
                        }
                    ],
                    output_config={
                        "effort": "low",
                        "format": {"type": "json_schema", "schema": ESQ},
                    },
                ),
            )
            for k, g in lotes.items()
        ]
        json.dump(
            {k: [x["n"] for x in g] for k, g in lotes.items()}, open(f_pet, "w")
        )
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
    total, n_ok = 0.0, 0
    hoy = datetime.date.today().isoformat()
    por_n = {x["n"]: x for x in m}
    with open(f_res, "w", encoding="utf-8") as fr:
        for rr in client.messages.batches.results(bid):
            if rr.result.type != "succeeded":
                continue
            msg = rr.result.message
            c = usd(modelo, msg.usage, lote=True)
            total += c
            txt = next((x.text for x in msg.content if x.type == "text"), "{}")
            try:
                res = json.loads(txt)["resultados"]
            except (ValueError, KeyError):
                continue
            for e in res:
                if e.get("id") in por_n:
                    fr.write(
                        json.dumps(
                            {
                                "n": e["id"],
                                "id": por_n[e["id"]]["id"],
                                "categoria": e["categoria"],
                                "comprobable_oficial": e["comprobable_oficial"],
                                "motivo": e["motivo"],
                                "modelo": modelo,
                                "variante": var,
                                "fecha": hoy,
                                "coste": c / len(res),
                                "autor": f"asistente:claude ({modelo}, lote)",
                            },
                            ensure_ascii=False,
                        )
                        + "\n"
                    )
                    n_ok += 1
    os.replace(f_id, f_id + ".hecho")
    print(
        f"TOTAL {total:.4f} USD · {n_ok}/{len(m)} etiquetas → {f_res}",
        flush=True,
    )
    if a.sobre in ("politica", "ejemplo7"):
        return
    if var == "haiku" and a.sobre != "diseno":
        comparar(a, m)
    else:
        comparar2(a, m)


DIR_FIJO = "data/api/clasificar_2026-11-10"  # donde está la referencia humana


def metricas(res, ref, usu, por_n, excluir=()):
    """res: {n: etiqueta}. Devuelve (frente al usuario, frente a Fable en
    las 80 menos las 50 menos los ejemplos)."""
    u = [n for n in usu if n in res]
    cat = sum(res[n]["categoria"] == usu[n]["categoria"] for n in u)
    com = sum(
        bool(res[n]["comprobable_oficial"]) == bool(usu[n]["comprobable"])
        for n in u
    )
    pos = [n for n in u if usu[n]["comprobable"]]
    vistos = sum(bool(res[n]["comprobable_oficial"]) for n in pos)
    demas = sum(
        bool(res[n]["comprobable_oficial"]) and not usu[n]["comprobable"]
        for n in u
    )
    f = [n for n in ref if n in res and n not in usu and n not in excluir]
    fc = sum(res[n]["categoria"] == ref[n]["categoria"] for n in f)
    fk = sum(
        bool(res[n]["comprobable_oficial"])
        == bool(ref[n]["comprobable_oficial"])
        for n in f
    )
    vistos_c = sum(
        comprobable_cifra(por_n[n]["literal"], res[n]["comprobable_oficial"])
        == "si"
        for n in pos
    )
    dud_u = sum(
        comprobable_cifra(por_n[n]["literal"], res[n]["comprobable_oficial"])
        == "dudoso"
        for n in u
    )
    dud_t = sum(
        comprobable_cifra(por_n[n]["literal"], res[n]["comprobable_oficial"])
        == "dudoso"
        for n in res
        if n in por_n
    )
    tru_t = sum(bool(res[n]["comprobable_oficial"]) for n in res if n in por_n)
    return {
        "n_u": len(u),
        "cat": cat,
        "com": com,
        "pos": len(pos),
        "vistos": vistos,
        "perdidos": len(pos) - vistos,
        "demas": demas,
        "n_f": len(f),
        "f_cat": fc,
        "f_com": fk,
        "vistos_c": vistos_c,
        "dud_u": dud_u,
        "dud_t": dud_t,
        "tru_t": tru_t,
    }


def comparar2(a, m):
    """Todas las variantes frente al USUARIO (las 50 revisadas) y frente a
    Fable (80 menos 50 menos ejemplos); coste real y proyectado."""
    carpeta = carpeta_de(a)
    usu = usuario()
    ref = {r["n"]: r for r in jl(f"{carpeta}/referencia.jsonl")}
    por_n = {x["n"]: x for x in cargar_muestra(a)}
    vs = [
        (
            "fable",
            ref,
            sum(r["coste_total_diseno_usd"] for r in list(ref.values())[:1])
            / max(1, len(ref)),
            "una petición con razonamiento (no lote)",
        )
    ]
    for f in sorted(os.listdir(carpeta)):
        if (
            f.startswith("resultados_")
            and f.endswith(".jsonl")
            and "local" not in f
            and not f.startswith(
                ("resultados_extraer_", "resultados_pol_", "resultados_ej7_")
            )
        ):
            rows = jl(f"{carpeta}/{f}")
            if rows and "coste" in rows[0]:
                vs.append(
                    (
                        f[len("resultados_") : -6],
                        {r["n"]: r for r in rows},
                        sum(r["coste"] for r in rows) / len(rows),
                        "lote",
                    )
                )
    out = []
    for nom, res, cpf, nota in vs:
        ex = set()
        if f"{carpeta}/{nom}_ejemplos.json" and os.path.exists(
            f"{carpeta}/{nom}_ejemplos.json"
        ):
            ex = set(json.load(open(f"{carpeta}/{nom}_ejemplos.json")))
        mt = metricas(res, ref, usu, por_n, ex)
        mt.update(nombre=nom, cpf=cpf, nota=nota, filas=len(res), ej=len(ex))
        out.append(mt)
    L = [
        "# Variantes frente al usuario y frente a Fable · "
        f"{datetime.date.today().isoformat()}",
        "",
        "Referencia humana: las 50 frases de revision_usuario.jsonl (de "
        "ellas, %d comprobables para el usuario). Frente a Fable: las "
        "80 del diseño menos esas 50 menos los ejemplos del fewshot. "
        "Coste por frase = lo realmente gastado entre las frases "
        "etiquetadas; proyección a %s textos en lote (Fable: el coste "
        "del diseño por frase, que no es un coste de aplicación: sirve "
        "de referencia, no de plan)." % (out[0]["pos"], f"{CORPUS:,}"),
        "",
        "| variante | cat. vs usuario | comprobable vs usuario | "
        "comprobables vistos | perdidos | de más | cat. vs Fable (n) | "
        "compr. vs Fable | vistos con regla cifra | «dudoso» (de las 50 "
        "/ de todas) | USD/frase | USD a %s |" % f"{CORPUS:,}",
        "|---|---|---|---|---|---|---|---|---|---|---|---|",
    ]
    for r in out:
        L.append(
            f"| {r['nombre']} | {r['cat']}/{r['n_u']} "
            f"({100 * r['cat'] / max(1, r['n_u']):.0f} %) | "
            f"{r['com']}/{r['n_u']} "
            f"({100 * r['com'] / max(1, r['n_u']):.0f} %) | "
            f"{r['vistos']}/{r['pos']} | {r['perdidos']} | {r['demas']} | "
            f"{r['f_cat']}/{r['n_f']} | {r['f_com']}/{r['n_f']} | "
            f"{r['vistos_c']}/{r['pos']} | {r['dud_u']} / {r['dud_t']} "
            f"de {r['tru_t']} | {r['cpf']:.5f} | "
            f"{r['cpf'] * CORPUS:.1f} |"
        )
    POL = ("prediccion", "propuesta", "opinion_mensaje")
    res_de = {nom: res for nom, res, _, _ in vs}
    for nom in res_de:
        base = nom[:-3] if nom.endswith("_v2") else None
        if base and base in res_de:
            r1, r2 = res_de[base], res_de[nom]
            com = [n for n in r1 if n in r2]
            L += [
                "",
                f"### Guía v2 frente a v1 ({nom} / {base}, {len(com)} "
                "frases en común)",
                "",
                "| categoría | v1 | v2 |",
                "|---|---|---|",
            ]
            for c in POL + (
                "anecdota_curiosidad",
                "sin_afirmacion",
                "dato_verificable",
            ):
                L.append(
                    f"| {c} | {sum(r1[n]['categoria'] == c for n in com)} | "
                    f"{sum(r2[n]['categoria'] == c for n in com)} |"
                )
            cam = [n for n in com if r1[n]["categoria"] != r2[n]["categoria"]]
            en_u = [n for n in cam if n in usu]
            L += [
                "",
                f"Cambian de categoría {len(cam)} frases; {len(en_u)} están "
                "entre las 50 del usuario (informativo: el usuario no "
                "evaluó amplitud):",
                "",
            ]
            for n in en_u:
                L.append(
                    f"- {n}: {r1[n]['categoria']} → {r2[n]['categoria']} "
                    f"(usuario: {usu[n]['categoria']})"
                )
            L.append("")
    # la parte automática va aparte: informe_variantes.md lleva secciones
    # escritas a mano y no se toca
    open(f"{carpeta}/informe_variantes_auto.md", "w", encoding="utf-8").write(
        "\n".join(L) + "\n"
    )
    print("\n".join(L[4:]) if len(L) > 4 else "\n".join(L))


# ---------- extracción de núcleos en entradas largas ----------
TAM_EXT, MAX_EXT, N_LARGAS, MAX_PAL_LARGA = 10, 8000, 60, 350

SIS_EXTRAER = (
    "\n\n---\n## Modo EXTRACCIÓN (prevalece sobre las instrucciones de "
    "formato anteriores)\n"
    "Recibirás ENTRADAS (e01…): un TEXTO (trozo de transcripción, a menudo "
    "largo y sin puntuación, que puede contener varias afirmaciones o "
    "ninguna) "
    "con ANTES y DESPUÉS como contexto (solo para entender; no extraigas "
    "del contexto). Para cada entrada devuelve la lista `afirmaciones` "
    "(0, 1 o varias). "
    "De cada afirmación con sustancia (dato, previsión, promesa, opinión "
    "política, anécdota con cifra…) devuelve: `nucleo` = cita LITERAL "
    "exacta y mínima copiada del TEXTO "
    "(máx. 40 palabras, sin cambiar ni corregir ninguna palabra, subcadena "
    "exacta del TEXTO), `categoria` y `comprobable_oficial` según la "
    "guía aplicada a ese núcleo, "
    "y `motivo` de máx. 25 palabras. No extraigas saludos, relleno ni "
    "frases sin contenido; una entrada sin nada que merezca recogerse "
    "devuelve lista vacía. "
    "Responde solo con el JSON pedido, un resultado por id, en el mismo orden."
)


def esquema_extraer(cods):
    it = {
        "type": "object",
        "additionalProperties": False,
        "required": ["nucleo", "categoria", "comprobable_oficial", "motivo"],
        "properties": {
            "nucleo": {"type": "string"},
            "categoria": {"type": "string", "enum": cods},
            "comprobable_oficial": {"type": "boolean"},
            "motivo": {"type": "string"},
        },
    }
    return {
        "type": "object",
        "additionalProperties": False,
        "required": ["resultados"],
        "properties": {
            "resultados": {
                "type": "array",
                "items": {
                    "type": "object",
                    "additionalProperties": False,
                    "required": ["id", "afirmaciones"],
                    "properties": {
                        "id": {"type": "string"},
                        "afirmaciones": {"type": "array", "items": it},
                    },
                },
            }
        },
    }


def muestra_larga(a):
    """~60 entradas largas (>70 palabras): 40 con motivo «frase mal cortada»
    y 20 de otros estratos. Fija extraccion_muestra.json con el contexto de
    dos formas: ±15 s completo y ±8 s recortado a ~150 caracteres por
    lado."""
    f = f"{carpeta_de(a)}/extraccion_muestra.json"
    if os.path.exists(f):
        return json.load(open(f, encoding="utf-8"))["muestra"]
    rnd = random.Random(SEMILLA)
    todas = [
        x
        for x in candidatas()
        if 70 < len(x["literal"].split()) <= MAX_PAL_LARGA
    ]
    ya = set()
    sel = repartir(
        [x for x in todas if x["estrato"] == "mal_cortada"], 40, rnd, ya
    )
    ya |= {x["id"] for x in sel}
    sel += repartir(
        [x for x in todas if x["estrato"] != "mal_cortada"],
        N_LARGAS - len(sel),
        rnd,
        ya,
    )
    sel.sort(key=lambda x: x["id"])
    for i, x in enumerate(sel):
        x["n"] = f"e{i + 1:02d}"
        segs = []
        try:
            segs = json.load(open(x["ruta"], encoding="utf-8")).get(
                "segmentos", []
            )
            ini, fin = (int(v) for v in x["origen"].split("#")[1].split("-"))
            t0, t1 = segs[ini]["inicio"], segs[min(fin, len(segs) - 1)]["fin"]
            ant = [
                s_
                for k, s_ in enumerate(segs)
                if k < ini and s_["fin"] >= t0 - 15
            ]
            des = [
                s_
                for k, s_ in enumerate(segs)
                if k > fin and s_["inicio"] <= t1 + 15
            ]
            ant8 = [s_ for s_ in ant if s_["fin"] >= t0 - 8]
            des8 = [s_ for s_ in des if s_["inicio"] <= t1 + 8]
        except (OSError, ValueError, IndexError, KeyError):
            ant = des = ant8 = des8 = []
        j = lambda L: " ".join(s_["texto"].strip() for s_ in L)
        x["ctx15"] = {"antes": j(ant), "despues": j(des)}
        x["ctx8"] = {"antes": j(ant8)[-150:], "despues": j(des8)[:150]}
        x.pop("ruta")
        x.pop("origen")
    os.makedirs(carpeta_de(a), exist_ok=True)
    json.dump(
        {
            "creada": datetime.datetime.now().isoformat(timespec="seconds"),
            "muestra": sel,
        },
        open(f, "w", encoding="utf-8"),
        ensure_ascii=False,
        indent=1,
    )
    return sel


def bloque_ext(x, ctx):
    c = x[f"ctx{ctx}"]
    return (
        f"### {x['n']}\nTEXTO: {x['literal']}\nANTES: "
        f"{c['antes'] or '—'}\nDESPUÉS: {c['despues'] or '—'}\n"
    )


def norm_ws(t):
    return re.sub(r"\s+", " ", t).strip().lower()


def fase_extraer(a):
    carpeta = carpeta_de(a)
    modelo = MODELO[a.modelo]
    m = muestra_ejemplo7(a) if a.sobre == "ejemplo7" else muestra_larga(a)
    var = (
        ("ej7_" if a.sobre == "ejemplo7" else "")
        + f"extraer_{a.modelo}_ctx{a.ctx}"
        + ("" if a.guia == "v1" else f"_{a.guia}")
    )
    cods = [
        t["codigo"]
        for t in json.load(open(f"{carpeta}/taxonomia.json", encoding="utf-8"))
    ]
    SIS = leer_guia(a.guia) + SIS_EXTRAER
    ESQ = esquema_extraer(cods)
    f_id, f_res = (
        f"{carpeta}/{var}_lote.id",
        f"{carpeta}/resultados_{var}.jsonl",
    )
    if os.path.exists(f_res) and not os.path.exists(f_id):
        sys.exit(f"Ya existe {f_res}: no se repite.")
    lotes = {
        f"x{i // TAM_EXT:03d}": m[i : i + TAM_EXT]
        for i in range(0, len(m), TAM_EXT)
    }
    ent = (
        sum(tok(bloque_ext(x, a.ctx)) for x in m)
        + len(lotes) * 150
        + tok(SIS) * 1.25
        + tok(SIS) * 0.1 * (len(lotes) - 1)
    )
    pin, pout = PRECIO[modelo]
    previsto = 0.5 * (ent * pin + len(m) * 120 * pout) / 1e6
    pc = peor_caso(ent, len(lotes) * MAX_EXT, modelo, True)
    if not os.path.exists(f_id):
        print(
            f"{var} ({modelo}): {len(m)} entradas largas · {len(lotes)} "
            f"peticiones · ~{int(ent):,} fichas · previsto "
            f"{previsto:.3f} USD · PEOR CASO {pc:.3f} USD",
            flush=True,
        )
        if a.tope is None or pc > a.tope:
            sys.exit(
                f"ABORTADO: peor caso {pc:.3f} USD > tope {a.tope} USD (o "
                "falta --tope). No se ha enviado nada."
            )
    anthropic = _anthropic()
    from anthropic.types.message_create_params import (
        MessageCreateParamsNonStreaming,
    )
    from anthropic.types.messages.batch_create_params import Request

    client = anthropic.Anthropic(max_retries=6)
    if os.path.exists(f_id):
        bid = open(f_id).read().strip()
        print("retomo lote", bid, flush=True)
    else:
        reqs = [
            Request(
                custom_id=k,
                params=MessageCreateParamsNonStreaming(
                    model=modelo,
                    max_tokens=MAX_EXT,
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
                                bloque_ext(x, a.ctx) for x in g
                            ),
                        }
                    ],
                    output_config={
                        "effort": "low",
                        "format": {"type": "json_schema", "schema": ESQ},
                    },
                ),
            )
            for k, g in lotes.items()
        ]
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
        time.sleep(30)
    por_n = {x["n"]: x for x in m}
    total = 0.0
    hoy = datetime.date.today().isoformat()
    with open(f_res, "w", encoding="utf-8") as fr:
        for rr in client.messages.batches.results(bid):
            if rr.result.type != "succeeded":
                continue
            msg = rr.result.message
            c = usd(modelo, msg.usage, lote=True)
            total += c
            try:
                res = json.loads(
                    next(
                        (x.text for x in msg.content if x.type == "text"), "{}"
                    )
                )["resultados"]
            except (ValueError, KeyError):
                continue
            for e in res:
                x = por_n.get(e.get("id"))
                if not x:
                    continue
                tx = norm_ws(x["literal"])
                buenos = [
                    n_
                    for n_ in e["afirmaciones"]
                    if norm_ws(n_["nucleo"]) and norm_ws(n_["nucleo"]) in tx
                ]
                fr.write(
                    json.dumps(
                        {
                            "n": x["n"],
                            "id": x["id"],
                            "afirmaciones": buenos,
                            "descartadas_no_subcadena": len(e["afirmaciones"])
                            - len(buenos),
                            "descartadas": [
                                n_
                                for n_ in e["afirmaciones"]
                                if n_ not in buenos
                            ],
                            "modelo": modelo,
                            "variante": var,
                            "fecha": hoy,
                            "coste": c / len(res),
                            "autor": f"asistente:claude ({modelo}, lote)",
                        },
                        ensure_ascii=False,
                    )
                    + "\n"
                )
    os.replace(f_id, f_id + ".hecho")
    print(f"TOTAL {total:.4f} USD → {f_res}", flush=True)


def informe_extraccion(a):
    carpeta = carpeta_de(a)
    m = {x["n"]: x for x in muestra_larga(a)}
    vs = {}
    for f in sorted(os.listdir(carpeta)):
        if f.startswith("resultados_extraer_") and f.endswith(".jsonl"):
            vs[f[len("resultados_") : -6]] = {
                r["n"]: r for r in jl(f"{carpeta}/{f}")
            }
    if not vs:
        sys.exit("Sin resultados de extracción.")
    # cuántas entradas largas hay en el corpus (para proyectar)
    cand = candidatas()
    n_largas = sum(1 for x in cand if len(x["literal"].split()) > 70)
    L = [
        f"\n## Extracción de núcleos en entradas largas ({len(m)} entradas "
        ">70 palabras; "
        f"{sum(1 for x in m.values() if x['estrato'] == 'mal_cortada')} "
        "con motivo «frase mal cortada») · "
        f"{datetime.date.today().isoformat()}",
        "",
        "Hoy esas entradas se dan por «dato no comprobable» o se ocultan. "
        f"En el corpus hay {n_largas:,} entradas de más de 70 palabras. "
        "Un núcleo vale si es subcadena exacta del texto (los demás se "
        "descartan y se cuentan).",
        "",
        "| variante | entradas con ≥1 núcleo | núcleos | descartados (no "
        "subcadena) | núcleos comprobables (dato_verificable y oficial) "
        "| entradas hoy descartadas que recuperan ≥1 comprobable | "
        "palabras/núcleo | USD/entrada | USD a %s entradas largas |"
        % f"{n_largas:,}",
        "|---|---|---|---|---|---|---|---|---|",
    ]
    stats = {}
    for v, res in vs.items():
        nuc = [(n, k) for n, r in res.items() for k in r["afirmaciones"]]
        compr = [(n, k) for n, k in nuc if k["comprobable_oficial"]]
        rec = {
            n
            for n, k in compr
            if m[n]["estado_actual"] in ("no_comprobable",)
            and m[n]["tipo_actual"] == "dato"
        }
        cpe = sum(r["coste"] for r in res.values()) / len(res)
        pal = sum(len(k["nucleo"].split()) for _, k in nuc) / max(1, len(nuc))
        stats[v] = (nuc, compr, rec)
        L.append(
            f"| {v} | "
            f"{sum(1 for r in res.values() if r['afirmaciones'])}/{len(res)} "
            f"| {len(nuc)} | "
            f"{sum(r['descartadas_no_subcadena'] for r in res.values())} "
            f"| {len(compr)} | {len(rec)} | {pal:.0f} | {cpe:.4f} | "
            f"{cpe * n_largas:.0f} |"
        )
    if "extraer_" and len(vs) > 1:
        ks = list(vs)
        for i in range(len(ks)):
            for j in range(i + 1, len(ks)):
                A, B = stats[ks[i]], stats[ks[j]]
                sa = {(n, norm_ws(k["nucleo"])[:40]) for n, k in A[1]}
                sb = {(n, norm_ws(k["nucleo"])[:40]) for n, k in B[1]}
                en_a = {n for n, _ in A[1]}
                en_b = {n for n, _ in B[1]}
                L.append(
                    f"\nComparación {ks[i]} / {ks[j]}: entradas con "
                    f"comprobables en ambas {len(en_a & en_b)}, solo en "
                    f"la primera {len(en_a - en_b)}, solo en la segunda "
                    f"{len(en_b - en_a)}."
                )
    open(f"{carpeta}/extraccion_informe_bruto.md", "w", encoding="utf-8").write(
        "\n".join(L) + "\n"
    )
    # candidatos a ejemplos buenos y malos (la valoración final es manual, en
    # informe_variantes.md)
    v0 = list(vs)[0]
    nuc = stats[v0][0]
    buenos = [
        (n, k)
        for n, k in nuc
        if k["comprobable_oficial"]
        and re.search(r"\d", k["nucleo"])
        and len(k["nucleo"].split()) <= 30
    ][:25]
    malos = [
        (n, k)
        for n, k in nuc
        if len(k["nucleo"].split()) > 35
        or (
            k["categoria"] == "dato_verificable"
            and not re.search(r"\d", k["nucleo"])
        )
        or (k["comprobable_oficial"] and not re.search(r"\d", k["nucleo"]))
    ][:25]
    with open(
        f"{carpeta}/extraccion_ejemplos_{v0}.md", "w", encoding="utf-8"
    ) as f:
        f.write(
            f"# Candidatos a ejemplos ({v0})\n\n## Posibles buenos\n"
            + "\n".join(
                f"- {n} [{k['categoria']}, "
                f"oficial={k['comprobable_oficial']}] «{k['nucleo']}» — "
                f"{k['motivo']}"
                for n, k in buenos
            )
        )
        f.write(
            "\n\n## Posibles malos\n"
            + "\n".join(
                f"- {n} [{k['categoria']}, "
                f"oficial={k['comprobable_oficial']}] «{k['nucleo']}» — "
                f"{k['motivo']}"
                for n, k in malos
            )
            + "\n"
        )
    print("\n".join(L))


# ---------- pasada completa sobre el corpus (por tramos, reanudable) ----------
CH_NORMAL, CH_LARGA = 1000, 500  # textos por lote de Message Batches
CACHE_CORPUS = "data/api/clasificar_cache.jsonl"
# ya resueltos por el triaje (publicidad, deporte, suceso): no se mandan
RESUELTO_TRIAJE = ("cuna", "deporte", "suceso")


IRRELEVANTE = "modelo/afirmaciones/irrelevante.csv"
# 1.076 textos con etiqueta pagada (Sonnet, Fable, usuario)
ETIQUETAS_LOCALES = "data/api/clasificar_2026-11-10/etiquetas_locales.jsonl"
CONTRASTADOS = ("coincide", "no_coincide", "otra_magnitud")


def reglas_irrelevante():
    """Reglas de modelo/afirmaciones/irrelevante.csv (activa = 1),
    compiladas. Las aplica también R (afirmaciones_limpiar, señal
    irrelevante_csv)."""
    out = []
    if os.path.exists(IRRELEVANTE):
        for r in csv.DictReader(open(IRRELEVANTE, encoding="utf-8")):
            if r["activa"] == "1":
                out.append(
                    (
                        r["motivo"],
                        re.compile(r["patron"], re.I),
                        re.compile(r["excepto"], re.I)
                        if r.get("excepto")
                        else None,
                    )
                )
    return out


def max_cifra(cifras):
    """Mayor número de una lista de cifras «1.800; 39.000» (-1 si no hay
    ninguno)."""
    v = []
    for t in (cifras or "").split(";"):
        m = re.match(r"^\s*(\d[\d.,]*)", t)
        if not m:
            continue
        s = m.group(1).rstrip(".,")
        try:
            v.append(
                float(s.replace(".", ""))
                if re.fullmatch(r"\d{1,3}(\.\d{3})+", s)
                else float(s.replace(",", "."))
            )
        except ValueError:
            pass
    return max(v) if v else -1


def motivo_local(x, tramo, reglas):
    """Por qué este texto NO se manda a la API (o None si se manda). Todo
    local y sin gasto (2026-11-12, usuario: «simplificar lo irrelevante»).
    Medido frente a 1.076 etiquetas: ninguna pérdida de comprobables del
    usuario ni de Fable (notas/plan_hechos.md)."""
    if x["tipo_actual"] != "dato":
        # 0 comprobables en 87 etiquetados
        return "tipo no dato (mensaje, predicción o propuesta)"
    if x["estado_actual"] in CONTRASTADOS:
        return "ya contrastada por regla"
    nota = x["nota_actual"] or ""
    if "«100 %» usado como" in nota:
        return "100 % suelto"
    # contratos puntuales, cálculos hipotéticos, daños de un suceso
    # (no_comprobable.csv)
    if "Triaje: sin serie oficial" in nota:
        return "sin serie oficial (triaje)"
    if tramo == "normales":
        if (
            "Cifras sin unidad ni porcentaje" in nota
            and max_cifra(x.get("cifras")) < 1000
        ):
            return "sin magnitud (sin cifra o menor de 1.000)"
        for mot, rx, ex in reglas:
            if rx.search(x["literal"]) and not (ex and ex.search(x["literal"])):
                return "irrelevante: " + mot
    return None


def corpus_items(tramo, motivos=None, dias=None):
    """Textos distintos por clasificar. normales = ≤70 palabras (±15 s, una
    categoría); largas = >70 palabras (extracción de núcleos, ±8 s). Se
    excluyen los ya resueltos por el triaje (cuña, deporte, suceso) y lo que
    las reglas locales dan por irrelevante (motivo_local; `motivos` es un
    Counter donde se cuenta cada exclusión). `dias`: solo piezas de los
    últimos N días (goteo). Cada texto lleva todos los afirmacion_id que lo
    repiten."""
    por = collections.OrderedDict()
    reglas = reglas_irrelevante()
    desde = (
        (datetime.date.today() - datetime.timedelta(days=dias)).isoformat()
        if dias
        else None
    )
    for x in sorted(candidatas(), key=lambda x: x["id"]):
        pal = len(x["literal"].split())
        if tramo == "normales" and (
            pal > 70 or x["estrato"] in RESUELTO_TRIAJE
        ):
            continue
        if tramo == "largas" and pal <= 70:
            continue
        m = motivo_local(x, tramo, reglas)
        if m:
            if motivos is not None:
                motivos[m] += 1
            continue
        if desde and (x["fecha"] or "")[:10] < desde:
            continue
        k = hashlib.md5(norm_ws(x["literal"]).encode()).hexdigest()[:16]
        if k in por:
            por[k]["ids"].append(x["id"])
        else:
            por[k] = dict(x, clave=k, ids=[x["id"]])
    return list(por.values())


def datos_entrenamiento():
    """(textos, etiquetas) del clasificador local: etiquetas_locales.jsonl +
    la caché del corpus (normales) unida a sus textos por clave."""
    vistos, X, y = set(), [], []

    def anadir(t, c):
        k = norm_ws(t)
        if k not in vistos:
            vistos.add(k)
            X.append(t)
            y.append(int(bool(c)))

    for l in open(ETIQUETAS_LOCALES, encoding="utf-8"):
        r = json.loads(l)
        anadir(r["texto"], r["comprobable"])
    por_clave = {
        k[1]: v for k, v in cache_corpus().items() if k[0] == "normales"
    }
    cd = "data/api/clasificar_2026-11-10/corpus"
    if os.path.isdir(cd):
        for f in sorted(os.listdir(cd)):
            if f.startswith("normales_") and f.endswith(".items.json"):
                for it in json.load(open(f"{cd}/{f}", encoding="utf-8")):
                    r = por_clave.get(it["clave"])
                    if r:
                        anadir(it["literal"], r["res"]["comprobable_oficial"])
    return X, y


def _rasgos(ts):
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


def modelo_local():
    """Clasificador local (TF-IDF + regresión logística) de «comprobable»
    entrenado con las etiquetas pagadas (datos_entrenamiento:
    etiquetas_locales.jsonl + caché del corpus; se reentrena solo en cada
    ejecución). Devuelve f(textos) -> P(comprobable) o None si no hay
    sklearn. Solo ORDENA (y, si se pide, corta por --umbral-local):
    validación cruzada 5 pliegues, AUC 0,85 con 4.474 etiquetas (2026-11-12;
    0,78 con 1.076); con umbral 0,10 deja fuera el 18 % de los textos y
    pierde 8 de 1.210 comprobables (0,7 %). `--fase reentrenar` lo mide y lo
    registra."""
    try:
        import numpy as np
        from scipy.sparse import hstack, csr_matrix
        from sklearn.feature_extraction.text import TfidfVectorizer
        from sklearn.linear_model import LogisticRegression
    except ImportError:
        return None
    X, y = datos_entrenamiento()
    v = TfidfVectorizer(ngram_range=(1, 2), min_df=2, sublinear_tf=True)
    A = hstack([v.fit_transform(X), csr_matrix(_rasgos(X))]).tocsr()
    lr = LogisticRegression(C=3, max_iter=2000, class_weight="balanced").fit(
        A, np.array(y)
    )
    print(
        f"  clasificador local entrenado con {len(X):,} textos etiquetados "
        f"({sum(y):,} comprobables)",
        flush=True,
    )
    return lambda ts: lr.predict_proba(
        hstack([v.transform(ts), csr_matrix(_rasgos(ts))]).tocsr()
    )[:, 1]


def fase_reentrenar(a):
    """Sin red ni gasto: reentrena el clasificador local con todas las
    etiquetas disponibles, lo mide (CV 5 pliegues) y lo anota en
    data/api/goteo/reentreno.log (para ver si el clasificador mejora con el
    goteo y cuánto podría ahorrar con --umbral-local)."""
    try:
        import numpy as np
        from scipy.sparse import hstack, csr_matrix
        from sklearn.feature_extraction.text import TfidfVectorizer
        from sklearn.linear_model import LogisticRegression
        from sklearn.metrics import roc_auc_score
        from sklearn.model_selection import StratifiedKFold, cross_val_predict
    except ImportError:
        sys.exit("Falta scikit-learn en .venv")
    X, y = datos_entrenamiento()
    y = np.array(y)
    v = TfidfVectorizer(ngram_range=(1, 2), min_df=2, sublinear_tf=True)
    A = hstack([v.fit_transform(X), csr_matrix(_rasgos(X))]).tocsr()
    p = cross_val_predict(
        LogisticRegression(C=3, max_iter=2000, class_weight="balanced"),
        A,
        y,
        cv=StratifiedKFold(5, shuffle=True, random_state=1),
        method="predict_proba",
    )[:, 1]
    lin = [
        f"{datetime.datetime.now().isoformat(timespec='seconds')} · "
        f"{len(y):,} textos ({int(y.sum()):,} comprobables) · AUC "
        f"{roc_auc_score(y, p):.3f}"
    ]
    for q in (0.10, 0.15, 0.20):
        low = p < q
        lin.append(
            f"umbral {q:.2f}: fuera {low.mean():.0%}, comprobables perdidos "
            f"{int(y[low].sum())}"
        )
    os.makedirs("data/api/goteo", exist_ok=True)
    msg = " · ".join(lin)
    open("data/api/goteo/reentreno.log", "a", encoding="utf-8").write(
        msg + "\n"
    )
    print(msg, flush=True)


def fase_ids_goteo(a):
    """Sin red ni gasto: ids de lo que Sonnet acaba de dar por comprobable
    en los lotes de hoy y aún sin contraste, para
    procesos/30_analizar/api_fuentes.py --ids. «Local primero»: se descartan
    los que ya contrastó una regla local (estado distinto de pendiente / sin
    indicador) y los que ya están en fuentes_cache.jsonl; se ordenan por
    probabilidad local y se corta en --max-ids. Escribe --salida (un id por
    línea)."""
    import api_fuentes as F

    carpeta = f"{carpeta_de(a)}/corpus"
    hoy = datetime.date.today()
    cache = cache_corpus()
    ids = []
    for f in sorted(os.listdir(carpeta)):
        m = re.match(r"(normales|largas)_\d+\.items\.json$", f)
        if (
            not m
            or datetime.date.fromtimestamp(os.path.getmtime(f"{carpeta}/{f}"))
            != hoy
        ):
            continue
        tramo = m.group(1)
        for it in json.load(open(f"{carpeta}/{f}", encoding="utf-8")):
            r = cache.get((tramo, it["clave"], version_corpus(tramo)))
            if not r:
                continue
            si = (
                r["res"].get("comprobable_final") == "si"
                if tramo == "normales"
                else any(
                    q.get("comprobable_final") == "si"
                    for q in r["res"].get("afirmaciones", [])
                )
            )
            if si:
                ids.extend(it["ids"])
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    lit, abiertos = {}, 0
    for i in dict.fromkeys(ids):
        row = con.execute(
            "SELECT literal, estado, nota_contraste FROM afirmacion WHERE "
            "id = ? AND tipo = 'dato' AND origen_tipo = 'transcripcion'",
            (i,),
        ).fetchone()
        if row and (
            row[1] == "pendiente"
            or (
                row[1] == "no_comprobable"
                and "No casa con ningún indicador" in (row[2] or "")
            )
        ):
            lit[i] = row[0]
    ya = F.cache_leer()
    hashes = {}
    sal = []
    for i, t in lit.items():
        h = F.hash_texto(t, F.MODELOS["sonnet"])
        if h in ya or h in hashes:
            continue
        hashes[h] = i
        sal.append(i)
    f_loc = modelo_local()
    if f_loc and sal:
        pr = f_loc([lit[i] for i in sal])
        sal = [i for _, i in sorted(zip(pr, sal), key=lambda z: -z[0])]
    n0 = len(sal)
    if a.max_ids is not None:
        sal = sal[: a.max_ids]
    os.makedirs(os.path.dirname(a.salida) or ".", exist_ok=True)
    open(a.salida, "w").write("".join(i + "\n" for i in sal))
    print(
        f"ids_goteo: {len(set(ids))} ids comprobables hoy · {len(lit)} "
        "siguen sin contraste (el resto, ya resuelto por reglas "
        f"locales) · {n0} textos nuevos para fuentes "
        f"(sin los ya en caché) · {len(sal)} enviados al fichero {a.salida}",
        flush=True,
    )


def ordenar_y_cortar(pend, a):
    """Orden de envío: primero lo más probable de ser comprobable
    (clasificador local); --umbral-local corta lo menos probable;
    --max-textos limita el envío (goteo). Sin sklearn, se queda el orden por
    id."""
    if not pend or not (a.orden_local or a.umbral_local is not None or a.goteo):
        return pend, None
    f = modelo_local()
    if f is None:
        print("  (sin scikit-learn: orden por id)", flush=True)
        return pend, None
    p = f([x["literal"] for x in pend])
    for x, q in zip(pend, p):
        x["p_local"] = float(q)
    pend = sorted(pend, key=lambda x: -x["p_local"])
    cortados = 0
    if a.umbral_local is not None:
        n0 = len(pend)
        pend = [x for x in pend if x["p_local"] >= a.umbral_local]
        cortados = n0 - len(pend)
    return pend, cortados


def version_corpus(tramo):
    return hashlib.md5(
        (
            leer_guia("v1")
            + (SIS_EXTRAER if tramo == "largas" else SIS_HAIKU_COLA)
            + tramo
        ).encode()
    ).hexdigest()[:8]


def cache_corpus():
    c = {}
    if os.path.exists(CACHE_CORPUS):
        for l in open(CACHE_CORPUS, encoding="utf-8"):
            try:
                r = json.loads(l)
                c[(r["tramo"], r["clave"], r["version"])] = r
            except ValueError:
                pass
    return c


def preparar_items(tramo, items):
    """Añade n, contexto y literal recortado a los textos de un lote."""
    if tramo == "normales":
        V.poner_contexto(items)
        for i, x in enumerate(items):
            x["n"] = f"c{i + 1:04d}"
            x["literal"] = recortar(x["literal"])
            x["contexto"] = recortar(x.get("contexto", x["literal"]), 160)
    else:
        por = collections.defaultdict(list)
        for x in items:
            por[x["ruta"]].append(x)
        for ruta, lst in por.items():
            try:
                segs = (
                    json.load(open(ruta, encoding="utf-8")).get("segmentos", [])
                    if ruta and os.path.exists(ruta)
                    else []
                )
            except (OSError, ValueError):
                segs = []
            for x in lst:
                try:
                    ini, fin = (
                        int(v) for v in x["origen"].split("#")[1].split("-")
                    )
                    t0, t1 = (
                        segs[ini]["inicio"],
                        segs[min(fin, len(segs) - 1)]["fin"],
                    )
                    ant = " ".join(
                        g["texto"].strip()
                        for k, g in enumerate(segs)
                        if k < ini and g["fin"] >= t0 - 8
                    )[-150:]
                    des = " ".join(
                        g["texto"].strip()
                        for k, g in enumerate(segs)
                        if k > fin and g["inicio"] <= t1 + 8
                    )[:150]
                except (ValueError, IndexError, KeyError):
                    ant = des = ""
                x["ctx8"] = {"antes": ant, "despues": des}
        for i, x in enumerate(items):
            x["n"] = f"e{i + 1:04d}"
            x["literal"] = recortar(x["literal"], MAX_PAL_LARGA)
    for x in items:
        x.pop("ruta", None)
        x.pop("origen", None)
    return items


def pet_corpus(tramo, g, SIS, ESQ, modelo):
    from anthropic.types.message_create_params import (
        MessageCreateParamsNonStreaming,
    )

    cont = "\n".join(
        (bloque_ext(x, 8) if tramo == "largas" else bloque(x)) for x in g
    )
    return MessageCreateParamsNonStreaming(
        model=modelo,
        max_tokens=MAX_EXT if tramo == "largas" else MAX_HAIKU,
        system=[
            {
                "type": "text",
                "text": SIS,
                "cache_control": {"type": "ephemeral"},
            }
        ],
        messages=[{"role": "user", "content": cont}],
        output_config={
            "effort": "low",
            "format": {"type": "json_schema", "schema": ESQ},
        },
    )


def peor_lote(tramo, items, SIS):
    tam = TAM_EXT if tramo == "largas" else TAM
    ent = (
        sum(
            tok(bloque_ext(x, 8) if tramo == "largas" else bloque(x))
            for x in items
        )
        + 100 * (len(items) // tam + 1)
        + tok(SIS) * 0.1 * (len(items) // tam + 1)
    )
    return peor_caso(
        ent,
        (len(items) // tam + 1) * (MAX_EXT if tramo == "largas" else MAX_HAIKU),
        SONNET,
        True,
    )


def leer_gasto(carpeta, tramo):
    """(gasto acumulado del tramo, gasto por día) de
    <dir>/corpus/gasto_<tramo>.json. El tope de una ejecución se mide contra
    el gasto de ESTA pasada (acumulado - acumulado al empezar), no contra el
    histórico; el del goteo, contra el de hoy (2026-11-12)."""
    f = f"{carpeta}/gasto_{tramo}.json"
    d = json.load(open(f)) if os.path.exists(f) else {}
    return float(d.get("usd", 0.0)), dict(d.get("dias", {}))


def fase_corpus(a):
    """Sonnet 5.5 en lote sobre el corpus, por tramos de textos distintos y
    reanudable (estado en <dir>/corpus/). --tope = gasto real de ESTA pasada
    + peor caso de los lotes en vuelo ≤ tope (desde 2026-11-12 no cuenta el
    acumulado histórico); al llegar, para limpiamente y se reanuda
    relanzando. Resultados en data/api/clasificar_cache.jsonl."""
    carpeta = f"{carpeta_de(a)}/corpus"
    os.makedirs(carpeta, exist_ok=True)
    tramo = a.tramo
    ver = version_corpus(tramo)
    cods = [
        t["codigo"]
        for t in json.load(
            open(f"{carpeta_de(a)}/taxonomia.json", encoding="utf-8")
        )
    ]
    SIS = leer_guia("v1") + (
        SIS_EXTRAER if tramo == "largas" else SIS_HAIKU_COLA
    )
    ESQ = esquema_extraer(cods) if tramo == "largas" else esquema_haiku(cods)
    ch = CH_LARGA if tramo == "largas" else CH_NORMAL
    modelo = SONNET
    motivos = collections.Counter()
    dias = a.dias if a.dias is not None else (3 if a.goteo else None)
    todos = corpus_items(tramo, motivos, dias)
    cache = cache_corpus()
    gasto, gasto_dias = leer_gasto(carpeta, tramo)
    # gasto acumulado al empezar: el --tope cuenta solo lo gastado en esta
    # pasada
    gasto0 = gasto
    hoy_s = datetime.date.today().isoformat()
    # lotes ya creados en este tramo
    en_lote = {}
    for f in sorted(os.listdir(carpeta)):
        if f.startswith(tramo + "_") and f.endswith(".items.json"):
            for it in json.load(open(f"{carpeta}/{f}", encoding="utf-8")):
                en_lote[it["clave"]] = f
    pend = [
        x
        for x in todos
        if (tramo, x["clave"], ver) not in cache and x["clave"] not in en_lote
    ]
    pend, cortados = ordenar_y_cortar(pend, a)
    c_item = 0.0013 if tramo == "largas" else 0.00114
    tope_dia = a.tope_dia if a.tope_dia is not None else 0.33
    # goteo diario: solo lo nuevo (últimos --dias días), relevante y con
    # tope de textos ≈ tope diario (normales 75 %, largas 25 %)
    if a.goteo:
        reparto = 0.25 if tramo == "largas" else 0.75
        # el tope diario cuenta solo el gasto de hoy en este tramo
        resto_dia = tope_dia * reparto - gasto_dias.get(hoy_s, 0.0)
        a.max_textos = min(
            a.max_textos or 10**9, max(0, int(resto_dia / c_item))
        )
        print(
            f"  goteo: tope diario del tramo {tope_dia * reparto:.3f} USD · "
            f"gastado hoy {gasto_dias.get(hoy_s, 0.0):.3f} → hasta "
            f"{a.max_textos} textos",
            flush=True,
        )
    if a.max_textos is not None:
        pend = pend[: a.max_textos]
    n_ids = sum(len(x["ids"]) for x in todos)
    if motivos:
        print(
            "  excluidos antes de la API por reglas locales: "
            + " · ".join(f"{m} {n:,}" for m, n in motivos.most_common())
            + f" (total {sum(motivos.values()):,} afirmaciones)",
            flush=True,
        )
    if cortados is not None:
        print(
            f"  clasificador local: {cortados:,} bajo el umbral"
            if a.umbral_local is not None
            else "  clasificador local: solo ordena",
            flush=True,
        )
    print(
        f"Tramo {tramo}: {len(todos):,} textos distintos ({n_ids:,} "
        "afirmaciones) · "
        f"{len(todos) - len([x for x in todos if (tramo, x['clave'], ver) not in cache]):,} "
        "ya en caché · "
        f"{len(pend):,} por enviar en lotes de {ch}",
        flush=True,
    )
    if a.estimar or a.construir:
        mu = random.Random(1).sample(
            pend or todos, min(200, len(pend or todos))
        )
        preparar_items(tramo, mu)
        tam = TAM_EXT if tramo == "largas" else TAM
        pc = peor_lote(tramo, mu, SIS) * len(pend) / max(1, len(mu))
        ent = sum(
            tok(bloque_ext(x, 8) if tramo == "largas" else bloque(x))
            for x in mu
        ) / len(mu)
        print(
            f"  entrada media ~{ent:.0f} fichas/texto · coste medido en "
            f"pruebas ~{c_item} USD/texto → ~{c_item * len(pend):.1f} "
            f"USD (lote); peor caso con max_tokens ~{pc:.0f} USD"
        )
        if a.construir:
            r = pet_corpus(tramo, mu[:tam], SIS, ESQ, modelo)
            json.dump(
                {k: v for k, v in r.items() if k != "messages"}
                | {
                    "messages": [
                        {
                            "role": "user",
                            "content": r["messages"][0]["content"][:800]
                            + " […]",
                        }
                    ]
                },
                open(
                    f"{carpeta}/peticion_ejemplo_{tramo}.json",
                    "w",
                    encoding="utf-8",
                ),
                ensure_ascii=False,
                indent=1,
            )
            print(
                "  petición de ejemplo (no enviada) → "
                f"{carpeta}/peticion_ejemplo_{tramo}.json"
            )
        return
    if not a.tope:
        sys.exit(
            "Falta --tope (gasto real de esta pasada + peor caso de los "
            "lotes en vuelo; el lanzador lo exige)."
        )
    anthropic = _anthropic()
    from anthropic.types.messages.batch_create_params import Request

    client = anthropic.Anthropic(max_retries=6)
    gasto_f = f"{carpeta}/gasto_{tramo}.json"
    tam = TAM_EXT if tramo == "largas" else TAM
    activos = {}  # id de lote -> (archivo de items, peor caso)
    for f in sorted(os.listdir(carpeta)):
        if f.startswith(tramo + "_") and f.endswith(".id"):
            activos[open(f"{carpeta}/{f}").read().strip()] = (f[:-3], 0.0)
    nuevos = 0
    while True:
        # crear lotes mientras haya presupuesto y hueco
        while (
            pend
            and len(activos) < a.paralelo
            and (a.max_lotes is None or nuevos < a.max_lotes)
        ):
            trozo = pend[:ch]
            preparar_items(tramo, trozo)
            pc = peor_lote(tramo, trozo, SIS)
            if (gasto - gasto0) + pc + sum(
                v[1] for v in activos.values()
            ) > a.tope:
                print(
                    f"PARO: gasto de esta pasada {gasto - gasto0:.2f} "
                    f"(acumulado {gasto:.2f}) + peor caso del siguiente "
                    f"lote {pc:.2f} + en vuelo > tope {a.tope}. Relanza "
                    "con más tope para seguir.",
                    flush=True,
                )
                pend = []
                break
            k = len(
                [
                    f
                    for f in os.listdir(carpeta)
                    if f.startswith(tramo + "_") and f.endswith(".items.json")
                ]
            )
            nombre = f"{tramo}_{k:03d}"
            reqs = [
                Request(
                    custom_id=f"r{i // tam:04d}",
                    params=pet_corpus(
                        tramo, trozo[i : i + tam], SIS, ESQ, modelo
                    ),
                )
                for i in range(0, len(trozo), tam)
            ]
            json.dump(
                [
                    {
                        "n": x["n"],
                        "clave": x["clave"],
                        "ids": x["ids"],
                        "literal": x["literal"],
                    }
                    for x in trozo
                ],
                open(f"{carpeta}/{nombre}.items.json", "w", encoding="utf-8"),
                ensure_ascii=False,
            )
            bid = client.messages.batches.create(requests=reqs).id
            open(f"{carpeta}/{nombre}.id", "w").write(bid)
            activos[bid] = (nombre, pc)
            pend = pend[ch:]
            nuevos += 1
            print(
                f"lote {nombre} enviado ({len(trozo)} textos, peor caso "
                f"{pc:.2f} USD) {bid}",
                flush=True,
            )
        if not activos:
            break
        time.sleep(45)
        for bid in list(activos):
            nombre, _ = activos[bid]
            b = client.messages.batches.retrieve(bid)
            if b.processing_status != "ended":
                print(
                    time.strftime("%H:%M"),
                    nombre,
                    b.processing_status,
                    "en curso:",
                    b.request_counts.processing,
                    flush=True,
                )
                continue
            items = {
                x["n"]: x
                for x in json.load(
                    open(f"{carpeta}/{nombre}.items.json", encoding="utf-8")
                )
            }
            tot, n_ok, n_desc = 0.0, 0, 0
            with open(CACHE_CORPUS, "a", encoding="utf-8") as fc:
                for rr in client.messages.batches.results(bid):
                    if rr.result.type != "succeeded":
                        continue
                    msg = rr.result.message
                    c = usd(modelo, msg.usage, lote=True)
                    tot += c
                    try:
                        res = json.loads(
                            next(
                                (
                                    x.text
                                    for x in msg.content
                                    if x.type == "text"
                                ),
                                "{}",
                            )
                        )["resultados"]
                    except (ValueError, KeyError):
                        continue
                    for e in res:
                        x = items.get(e.get("id"))
                        if not x:
                            continue
                        if tramo == "largas":
                            tx = norm_ws(x["literal"])
                            buenos = [
                                q
                                for q in e["afirmaciones"]
                                if norm_ws(q["nucleo"])
                                and norm_ws(q["nucleo"]) in tx
                            ]
                            n_desc += len(e["afirmaciones"]) - len(buenos)
                            for q in buenos:
                                q["comprobable_final"] = comprobable_cifra(
                                    q["nucleo"], q["comprobable_oficial"]
                                )
                            r_ = {"afirmaciones": buenos}
                        else:
                            r_ = {
                                k: e[k]
                                for k in (
                                    "categoria",
                                    "comprobable_oficial",
                                    "motivo",
                                )
                            }
                            r_["comprobable_final"] = comprobable_cifra(
                                x["literal"], e["comprobable_oficial"]
                            )
                        fc.write(
                            json.dumps(
                                {
                                    "tramo": tramo,
                                    "clave": x["clave"],
                                    "version": ver,
                                    "ids": x["ids"],
                                    "res": r_,
                                    "coste": c / len(res),
                                    "modelo": modelo,
                                    "fecha": datetime.date.today().isoformat(),
                                    "autor": f"asistente:claude ({modelo}, "
                                    "lote) + "
                                    "regla:comprobable-cifra-v1",
                                },
                                ensure_ascii=False,
                            )
                            + "\n"
                        )
                        n_ok += 1
            gasto += tot
            gasto_dias[hoy_s] = round(gasto_dias.get(hoy_s, 0.0) + tot, 6)
            json.dump({"usd": gasto, "dias": gasto_dias}, open(gasto_f, "w"))
            os.replace(f"{carpeta}/{nombre}.id", f"{carpeta}/{nombre}.hecho")
            del activos[bid]
            print(
                f"lote {nombre} terminado: {n_ok}/{len(items)} textos · "
                f"{tot:.3f} USD · acumulado {gasto:.3f} USD · núcleos "
                f"descartados {n_desc}",
                flush=True,
            )
        if not pend and not activos:
            break
        if a.max_lotes is not None and nuevos >= a.max_lotes and not activos:
            break
    print(
        f"FIN tramo {tramo}: gasto acumulado {gasto:.3f} USD · pendientes "
        f"de enviar {len(pend):,}",
        flush=True,
    )


def exportar_corpus(a):
    """CSV afirmacion_id → etiqueta (sin red). Para largas, una fila por
    núcleo."""
    carpeta = carpeta_de(a)
    n = 0
    with open(
        f"{carpeta}/corpus_etiquetas.csv", "w", encoding="utf-8", newline=""
    ) as f:
        w = csv.writer(f)
        w.writerow(
            [
                "afirmacion_id",
                "tramo",
                "nucleo",
                "categoria",
                "comprobable_oficial",
                "comprobable_final",
                "motivo",
                "autor",
                "fecha",
            ]
        )
        for (tramo, clave, ver), r in cache_corpus().items():
            if ver != version_corpus(tramo):
                continue
            filas = (
                [("", r["res"])]
                if tramo == "normales"
                else [(q["nucleo"], q) for q in r["res"]["afirmaciones"]]
            )
            for nuc, q in filas:
                for i in r["ids"]:
                    w.writerow(
                        [
                            i,
                            tramo,
                            nuc,
                            q["categoria"],
                            q["comprobable_oficial"],
                            q["comprobable_final"],
                            q["motivo"],
                            r["autor"],
                            r["fecha"],
                        ]
                    )
                    n += 1
    print(f"{n} filas → {carpeta}/corpus_etiquetas.csv")


# ------ prueba dirigida de guía (v1 frente a v2) con Fable como juez ----------
POL_TIPOS = ("mitin", "rueda_prensa", "parlamento", "debate", "entrevista")
IMPLICITA = re.compile(
    r"\b(hay que|tenemos que|debemos|deber[íi]amos|nuestro compromiso|vamos "
    r"a|proponemos|nos comprometemos|es necesario que|es urgente|"
    r"seguramente|todo indica|lo m[áa]s probable|acabar[áa]|acabaremos|"
    r"ser[áa] necesario|habr[áa] que)\b",
    re.I,
)
TITULO_CARGO = re.compile(
    r"ministr|president|portavoz|l[íi]der|candidat|alcald|consejer|diputad|"
    r"senador|secretari|vicepresident|feij[óo]o|s[áa]nchez|abascal|"
    r"ayuso|d[íi]az",
    re.I,
)
N_POL = 100


def muestra_politica(a):
    """100 frases de actores políticos (mítines, ruedas de prensa,
    Parlamento, debates y entrevistas a cargos), que no estén en las 303 de
    la muestra ni en los lotes ya enviados de la pasada
    (corpus/normales_*.items.json). Cuotas: dato 25, mensaje 25, prediccion
    15, propuesta 10 y 25 con marcas de promesa o previsión implícita (hay
    que…, vamos a…, seguramente…) de cualquier tipo."""
    f = f"{carpeta_de(a)}/politica/muestra.json"
    if os.path.exists(f):
        return json.load(open(f, encoding="utf-8"))["muestra"]
    excl = {
        x["id"]
        for x in json.load(
            open(f"{carpeta_de(a)}/muestra.json", encoding="utf-8")
        )["muestra"]
    }
    cd = f"{carpeta_de(a)}/corpus"
    if os.path.isdir(cd):
        for g in os.listdir(cd):
            if g.endswith(".items.json"):
                for it in json.load(open(f"{cd}/{g}", encoding="utf-8")):
                    excl.update(it["ids"])
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    piezas = {
        fid: (tit or "", (pub or "")[:10], tp)
        for fid, tit, pub, tp in con.execute(
            "SELECT fuente_id, titulo, publicado_en, tipo_pieza FROM pieza "
            "WHERE fuente_id IS NOT NULL"
        )
    }
    pool = []
    q = """SELECT a.id, a.origen_id, a.literal, a.tipo, a.estado,
           a.nota_contraste, a.quien_literal, t.ruta_json, t.fuente_id
           FROM afirmacion a JOIN transcripcion t
           ON t.id = substr(a.origen_id, 1, instr(a.origen_id, '#') - 1)
           WHERE a.origen_tipo = 'transcripcion'"""
    for i, o, lit, tipo, estado, nota, quien, ruta, fid in con.execute(q):
        tit, fecha, tp = piezas.get(fid, ("", "", None))
        if (
            i in excl
            or tp not in POL_TIPOS
            or not (6 <= len(lit.split()) <= 70)
        ):
            continue
        if tp == "entrevista" and not TITULO_CARGO.search(tit):
            continue
        est = estrato_de(tipo, estado, nota)
        if est in RESUELTO_TRIAJE:
            continue
        pool.append(
            {
                "id": i,
                "origen": o,
                "literal": lit,
                "tipo_actual": tipo,
                "estado_actual": estado,
                "nota_actual": (nota or "")[:160],
                "quien": quien or "?",
                "ruta": ruta,
                "programa": tit[:80],
                "fecha": fecha,
                "estrato": "pol_" + tp,
                "pieza_tipo": tp,
                "_impl": bool(IMPLICITA.search(lit)),
            }
        )
    rnd = random.Random(SEMILLA)
    ya = set()
    sel = []
    for nombre, filtro, n in (
        ("pol_implicita", lambda x: x["_impl"], 25),
        ("pol_propuesta", lambda x: x["tipo_actual"] == "propuesta", 10),
        ("pol_prediccion", lambda x: x["tipo_actual"] == "prediccion", 15),
        ("pol_mensaje", lambda x: x["tipo_actual"] == "mensaje", 25),
        ("pol_dato", lambda x: x["tipo_actual"] == "dato", 25),
    ):
        # repartido entre tipos de pieza (mitin, rueda de prensa…) y programas
        porp = collections.defaultdict(list)
        for x in pool:
            if filtro(x) and x["id"] not in ya:
                porp[x["pieza_tipo"]].append(x)
        cuota = {t: n // len(porp) for t in porp} if porp else {}
        for t in sorted(porp):
            for x in repartir(
                porp[t],
                cuota[t]
                + (
                    1 if sorted(porp).index(t) < n - cuota[t] * len(porp) else 0
                ),
                rnd,
                ya,
            ):
                sel.append(dict(x, estrato=nombre + ":" + t))
                ya.add(x["id"])
    sel.sort(key=lambda x: x["id"])
    V.poner_contexto(sel)
    for i, x in enumerate(sel):
        x["n"] = f"p{i + 1:03d}"
        x["literal"] = recortar(x["literal"])
        x["contexto"] = recortar(x.get("contexto", x["literal"]), 160)
        for k in ("ruta", "origen", "_impl"):
            x.pop(k, None)
    os.makedirs(os.path.dirname(f), exist_ok=True)
    json.dump(
        {
            "creada": datetime.datetime.now().isoformat(timespec="seconds"),
            "estratos": dict(collections.Counter(x["estrato"] for x in sel)),
            "muestra": sel,
        },
        open(f, "w", encoding="utf-8"),
        ensure_ascii=False,
        indent=1,
    )
    return sel


SIS_JUEZ = """Eres el juez de referencia de una hemeroteca de FUENTES \
PRIMARIAS sobre política española (radio, televisión, mítines y ruedas de \
prensa transcritos automáticamente; puede haber errores de oído). Clasificas \
cada FRASE (con su contexto de ±15 s, solo para entender quién habla y de qué) \
en UNA categoría de una lista cerrada y dices si es «comprobable con fuente \
oficial».

CATEGORÍAS:
{taxonomia}

DEFINICIÓN AMPLIADA PARA LO POLÍTICO (criterio del usuario del proyecto): \
`prediccion`, `propuesta` y `opinion_mensaje` no necesitan fuente oficial, y a \
la hemeroteca le interesa recogerlas aunque sean dudosas (más cobertura, \
aunque haya algo de ruido). En caso de duda entre estas tres y \
`anecdota_curiosidad` o `sin_afirmacion`, gana la categoría política si la \
dice un actor político o trata de política pública. Las promesas implícitas \
(«hay que…», «nuestro compromiso es…», «vamos a…») son `propuesta`; las \
previsiones con «seguramente», «todo indica…» son `prediccion`. Si la frase \
afirma un hecho o cifra presente sobre España que un organismo oficial publica \
o podría publicar, es `dato_verificable` aunque venga envuelta en un mensaje \
político.

`comprobable_oficial` es true solo si existe, o es razonable que exista, una \
cifra publicada por un organismo oficial que permita contrastar ESA frase; \
false para promesas, previsiones, opiniones, anécdotas, hipótesis, publicidad \
y cifras sin referente.

Para cada id devuelve categoria (código exacto), comprobable_oficial y un \
motivo de MÁXIMO 12 palabras. Razona con brevedad (el razonamiento cuenta como \
salida y la petición se corta si se agota). Responde solo con el JSON pedido, \
un resultado por id, en el mismo orden."""


def fase_juez(a):
    carpeta = carpeta_de(a)
    m = muestra_ejemplo7(a) if a.sobre == "ejemplo7" else muestra_politica(a)
    salida = (
        "resultados_ej7_fable.jsonl"
        if a.sobre == "ejemplo7"
        else "resultados_pol_fable.jsonl"
    )
    tax = json.load(open(f"{carpeta}/taxonomia.json", encoding="utf-8"))
    cods = [t["codigo"] for t in tax]
    SIS = SIS_JUEZ.replace(
        "{taxonomia}",
        "\n".join(f"- `{t['codigo']}`: {t['definicion']}" for t in tax),
    )
    cont = "\n".join(bloque(x) for x in m)
    ent = tok(SIS) + tok(cont) + tok(json.dumps(esquema_haiku(cods)))
    pc = peor_caso(ent, a.max_salida)
    print(
        f"Juez Fable: {len(m)} frases · ~{ent:,} fichas de entrada · PEOR "
        f"CASO {pc:.2f} USD (max_tokens {a.max_salida:,})",
        flush=True,
    )
    if a.estimar or a.construir:
        return
    if not a.tope or pc > a.tope:
        sys.exit(
            f"ABORTADO: peor caso {pc:.2f} USD > tope {a.tope}. No se ha "
            "enviado nada."
        )
    anthropic = _anthropic()

    client = anthropic.Anthropic(max_retries=3, timeout=3600)
    with client.beta.messages.stream(
        model=FABLE,
        max_tokens=a.max_salida,
        betas=[BETA_FALLBACK],
        fallbacks="default",
        system=SIS,
        messages=[{"role": "user", "content": cont}],
        output_config={
            "effort": "medium",
            "format": {"type": "json_schema", "schema": esquema_haiku(cods)},
        },
    ) as s_:
        msg = s_.get_final_message()
    u = msg.usage
    coste = usd(msg.model, u)
    det = getattr(u, "output_tokens_details", None)
    json.dump(
        {
            "modelo": msg.model,
            "stop_reason": msg.stop_reason,
            "usage": u.model_dump(),
            "coste_usd": round(coste, 4),
        },
        open(
            f"{carpeta}/politica/juez_respuesta{'_ej7' if a.sobre == 'ejemplo7' else ''}.json",
            "w",
            encoding="utf-8",
        ),
        ensure_ascii=False,
        indent=1,
    )
    print(
        f"Respuesta: {msg.model} · stop {msg.stop_reason} · entrada "
        f"{u.input_tokens:,} · salida {u.output_tokens:,} · detalle "
        f"{det and det.model_dump()} · COSTE {coste:.4f} USD",
        flush=True,
    )
    if msg.stop_reason == "refusal":
        sys.exit("refusal")
    txt = "".join(b.text for b in msg.content if b.type == "text")
    if msg.stop_reason == "max_tokens":
        sys.exit(
            "Cortado por max_tokens; nada guardado (ver juez_respuesta.json)."
        )
    res = json.loads(txt)["resultados"]
    por_n = {x["n"]: x for x in m}
    with open(f"{carpeta}/{salida}", "w", encoding="utf-8") as f:
        for e in res:
            if e["id"] in por_n:
                f.write(
                    json.dumps(
                        {
                            "n": e["id"],
                            "id": por_n[e["id"]]["id"],
                            "categoria": e["categoria"],
                            "comprobable_oficial": e["comprobable_oficial"],
                            "motivo": e["motivo"],
                            "modelo": msg.model,
                            "coste": coste / len(res),
                            "autor": f"asistente:claude ({msg.model}, juez)",
                        },
                        ensure_ascii=False,
                    )
                    + "\n"
                )
    print(f"{len(res)} etiquetas del juez → {carpeta}/{salida}")


def informe_politica(a):
    carpeta = carpeta_de(a)
    m = {x["n"]: x for x in muestra_politica(a)}
    J = {r["n"]: r for r in jl(f"{carpeta}/resultados_pol_fable.jsonl")}
    V_ = {
        v: {r["n"]: r for r in jl(f"{carpeta}/resultados_pol_{v}.jsonl")}
        for v in ("sonnet", "sonnet_v2")
        if os.path.exists(f"{carpeta}/resultados_pol_{v}.jsonl")
    }
    cats = ("propuesta", "prediccion", "opinion_mensaje", "dato_verificable")
    L = [
        "## Prueba dirigida de guía: 100 frases de actores políticos, juez "
        f"Fable 5.2 · {datetime.date.today().isoformat()}",
        "",
        "Muestra: "
        + ", ".join(
            f"{k} {v}"
            for k, v in sorted(
                collections.Counter(
                    x["estrato"].split(":")[1] for x in m.values()
                ).items()
            )
        )
        + ". Juez: Fable con la taxonomía de 13 códigos y la definición "
        "ampliada del usuario (sin ver las guías v1 ni v2).",
        "",
    ]
    st = {}
    for v, res in V_.items():
        com = [n for n in J if n in res]
        acu = sum(res[n]["categoria"] == J[n]["categoria"] for n in com)
        s_ = {"n": len(com), "acuerdo": acu}
        for c in cats:
            tp = sum(
                1
                for n in com
                if res[n]["categoria"] == c and J[n]["categoria"] == c
            )
            pred = sum(1 for n in com if res[n]["categoria"] == c)
            real = sum(1 for n in com if J[n]["categoria"] == c)
            s_[c] = (tp, pred, real)
        s_["compr_true"] = sum(bool(res[n]["comprobable_oficial"]) for n in com)
        s_["compr_ok"] = sum(
            bool(res[n]["comprobable_oficial"])
            == bool(J[n]["comprobable_oficial"])
            for n in com
        )
        s_["compr_tp"] = sum(
            bool(res[n]["comprobable_oficial"])
            and bool(J[n]["comprobable_oficial"])
            for n in com
        )
        s_["compr_fp"] = sum(
            bool(res[n]["comprobable_oficial"])
            and not J[n]["comprobable_oficial"]
            for n in com
        )
        s_["compr_fn"] = sum(
            (not res[n]["comprobable_oficial"])
            and bool(J[n]["comprobable_oficial"])
            for n in com
        )
        s_["coste"] = sum(r["coste"] for r in res.values()) / len(res)
        st[v] = s_
    L += [
        "| guía | acuerdo con Fable | "
        + " | ".join(f"{c} precisión / exhaustividad (juez)" for c in cats)
        + " | comprobables (guía / juez) | acuerdo comprobable | ganados | "
        "perdidos | USD/frase |",
        "|---|---|" + "---|" * (len(cats) + 5),
    ]
    pc = lambda a_, b_: f"{100 * a_ / b_:.0f} %" if b_ else "—"
    for v, s_ in st.items():
        J_true = sum(bool(J[n]["comprobable_oficial"]) for n in J)
        L.append(
            f"| {v} | {s_['acuerdo']}/{s_['n']} "
            f"({pc(s_['acuerdo'], s_['n'])}) | "
            + " | ".join(
                f"{pc(s_[c][0], s_[c][1])} / {pc(s_[c][0], s_[c][2])} "
                f"({s_[c][2]})"
                for c in cats
            )
            + f" | {s_['compr_true']} / {J_true} | "
            f"{s_['compr_ok']}/{s_['n']} | +{s_['compr_tp']} bien | "
            f"{s_['compr_fn']} perdidos, {s_['compr_fp']} de más | "
            f"{s_['cost'] if 'cost' in s_ else s_['coste']:.5f} |"
        )
    # criterio explícito
    L += [
        "",
        "**Criterio (fijado antes de ver los resultados):** gana v2 solo si "
        "la exhaustividad (frente al juez) de `propuesta` Y de "
        "`prediccion` no baja y su suma sube, y la de "
        "`dato_verificable` no baja. Si no, se queda v1.",
        "",
    ]
    if len(st) == 2:
        a1, a2 = st["sonnet"], st["sonnet_v2"]
        rec = lambda s_, c: (s_[c][0] / s_[c][2]) if s_[c][2] else 0
        ok = (
            rec(a2, "propuesta") >= rec(a1, "propuesta")
            and rec(a2, "prediccion") >= rec(a1, "prediccion")
            and rec(a2, "propuesta") + rec(a2, "prediccion")
            > rec(a1, "propuesta") + rec(a1, "prediccion")
            and rec(a2, "dato_verificable") >= rec(a1, "dato_verificable")
        )
        L += [
            f"Exhaustividad v1 → v2: propuesta {rec(a1, 'propuesta'):.2f} → "
            f"{rec(a2, 'propuesta'):.2f}; prediccion "
            f"{rec(a1, 'prediccion'):.2f} → "
            f"{rec(a2, 'prediccion'):.2f}; dato_verificable "
            f"{rec(a1, 'dato_verificable'):.2f} → "
            f"{rec(a2, 'dato_verificable'):.2f}.",
            f"**Guía ganadora: {'v2' if ok else 'v1'}.**",
            "",
        ]
        cam = [
            n
            for n in J
            if n in V_["sonnet"]
            and n in V_["sonnet_v2"]
            and V_["sonnet"][n]["categoria"] != V_["sonnet_v2"][n]["categoria"]
        ]
        L.append(
            f"Cambian de categoría entre v1 y v2: {len(cam)} frases; de "
            "ellas v2 acierta (según el juez) en "
            f"{sum(V_['sonnet_v2'][n]['categoria'] == J[n]['categoria'] for n in cam)} "
            "y v1 en "
            f"{sum(V_['sonnet'][n]['categoria'] == J[n]['categoria'] for n in cam)}."
        )
        L += ["", "Matriz juez → v1 (solo categorías políticas y dato):", ""]
        for v, res in V_.items():
            mc = collections.Counter(
                (J[n]["categoria"], res[n]["categoria"])
                for n in J
                if n in res and J[n]["categoria"] != res[n]["categoria"]
            )
            L.append(
                f"- {v}, desacuerdos más frecuentes (juez → guía): "
                + "; ".join(f"{c}→{d} {k}" for (c, d), k in mc.most_common(8))
            )
    open(f"{carpeta}/politica/informe_guia.md", "w", encoding="utf-8").write(
        "\n".join(L) + "\n"
    )
    print("\n".join(L))


EJEMPLO7 = [
    "afi_c6a843e7d6e0a63a",
    "afi_510cae1b4b26a9fe",
    "afi_3c5ff518b06c6bad",
    "afi_af51572c27f55819",
    "afi_d998256fb4fcb3a0",
    "afi_3068d95e676f0ce4",
    "afi_481d1557a4734ab4",
]


def muestra_ejemplo7(a):
    """7 afirmaciones de «Las 6 de Hoy por Hoy» (SER, 2026-11-09) que el
    usuario quiere ver como ejemplo de antes y después (bloque aparte)."""
    f = f"{carpeta_de(a)}/politica/ejemplo7.json"
    if os.path.exists(f):
        return json.load(open(f, encoding="utf-8"))["muestra"]
    todas = {x["id"]: x for x in candidatas() if x["id"] in EJEMPLO7}
    sel = [todas[i] for i in EJEMPLO7 if i in todas]
    V.poner_contexto(sel)
    # ctx8 (antes/después) y recorte; quita ruta/origen
    preparar_items("largas", sel)
    for i, x in enumerate(sel):
        x["n"] = f"q{i + 1}"
        x["contexto"] = recortar(x.get("contexto", x["literal"]), 160)
    os.makedirs(os.path.dirname(f), exist_ok=True)
    json.dump(
        {"muestra": sel},
        open(f, "w", encoding="utf-8"),
        ensure_ascii=False,
        indent=1,
    )
    return sel


def jl(p):
    return [json.loads(l) for l in open(p, encoding="utf-8") if l.strip()]


def comparar(a, m):
    carpeta = carpeta_de(a)
    ref = {r["n"]: r for r in jl(f"{carpeta}/referencia.jsonl")}
    hai = {r["n"]: r for r in jl(f"{carpeta}/resultados_haiku.jsonl")}
    por_n = {x["n"]: x for x in m}
    com = [n for n in ref if n in hai]
    # etiquetas de Haiku sin referencia de Fable: para revisar
    solo = [n for n in hai if n not in ref and n in por_n]
    with open(
        f"{carpeta}/haiku_sin_referencia.csv", "w", encoding="utf-8", newline=""
    ) as f:
        w = csv.writer(f)
        w.writerow(
            [
                "n",
                "frase",
                "contexto_corto",
                "haiku",
                "haiku_comprobable",
                "haiku_motivo",
                "revision",
            ]
        )
        for n in sorted(solo):
            w.writerow(
                [
                    n,
                    por_n[n]["literal"],
                    por_n[n]["contexto"][:300],
                    hai[n]["categoria"],
                    hai[n]["comprobable_oficial"],
                    hai[n]["motivo"],
                    "",
                ]
            )
    if not com:
        sys.exit("Nada que comparar.")
    ok = sum(ref[n]["categoria"] == hai[n]["categoria"] for n in com)
    okc = sum(
        ref[n]["comprobable_oficial"] == hai[n]["comprobable_oficial"]
        for n in com
    )
    cats = sorted(
        {ref[n]["categoria"] for n in com} | {hai[n]["categoria"] for n in com}
    )
    L = [
        f"# Haiku frente a Fable (referencia) · {len(com)} frases · "
        f"{datetime.date.today().isoformat()}",
        "",
        f"- Coincidencia en categoría: **{ok}/{len(com)} "
        f"({100 * ok / len(com):.0f} %)**",
        "- Coincidencia en «comprobable con fuente oficial»: "
        f"**{okc}/{len(com)} ({100 * okc / len(com):.0f} %)**",
    ]
    ct = collections.Counter(
        (ref[n]["comprobable_oficial"], hai[n]["comprobable_oficial"])
        for n in com
    )
    L += [
        f"- Comprobable (Fable→Haiku): sí→sí {ct[(True, True)]}, sí→no "
        f"{ct[(True, False)]}, no→sí {ct[(False, True)]}, no→no "
        f"{ct[(False, False)]}",
        "",
        "## Por categoría de Fable",
        "",
        "| categoría | n | coinciden | % | precisión de Haiku al decirla | "
        "comprobable igual |",
        "|---|---|---|---|---|---|",
    ]
    for c in cats:
        n_f = [n for n in com if ref[n]["categoria"] == c]
        n_h = [n for n in com if hai[n]["categoria"] == c]
        k = sum(hai[n]["categoria"] == c for n in n_f)
        kc = sum(
            ref[n]["comprobable_oficial"] == hai[n]["comprobable_oficial"]
            for n in n_f
        )
        L.append(
            f"| {c} | {len(n_f)} | {k} | "
            f"{100 * k / len(n_f) if n_f else 0:.0f} | "
            f"{f'{100 * k / len(n_h):.0f} %' if n_h else '—'} | "
            f"{f'{kc}/{len(n_f)}' if n_f else '—'} |"
        )
    mc = collections.Counter(
        (ref[n]["categoria"], hai[n]["categoria"]) for n in com
    )
    with open(
        f"{carpeta}/matriz_confusion.csv", "w", encoding="utf-8", newline=""
    ) as f:
        w = csv.writer(f)
        w.writerow(["fable \\ haiku"] + cats)
        for c in cats:
            w.writerow([c] + [mc[(c, d)] for d in cats])
    L += ["", "## Confusiones más frecuentes (Fable → Haiku)", ""]
    for (c, d), k in mc.most_common():
        if c != d and len(L) < 80:
            L.append(f"- {c} → {d}: {k}")
    L += ["", "Matriz completa: matriz_confusion.csv", ""]
    # relación con la regla actual
    L += [
        "## Qué hacía la regla actual (según Fable)",
        "",
        "| tipo actual | " + " | ".join(cats) + " |",
        "|---|" + "---|" * len(cats),
    ]
    for t in sorted({ref[n]["tipo_actual"] for n in com}):
        L.append(
            f"| {t} | "
            + " | ".join(
                str(
                    sum(
                        1
                        for n in com
                        if ref[n]['tipo_actual'] == t
                        and ref[n]['categoria'] == c
                    )
                )
                for c in cats
            )
            + " |"
        )
    open(f"{carpeta}/informe_haiku.md", "w", encoding="utf-8").write(
        "\n".join(L) + "\n"
    )
    # 15 desacuerdos repartidos entre los pares más frecuentes (más confusos
    # primero), o en comprobable
    rnd = random.Random(SEMILLA)
    des = [
        n
        for n in com
        if ref[n]["categoria"] != hai[n]["categoria"]
        or ref[n]["comprobable_oficial"] != hai[n]["comprobable_oficial"]
    ]
    por_par = collections.defaultdict(list)
    for n in des:
        por_par[(ref[n]["categoria"], hai[n]["categoria"])].append(n)
    for l in por_par.values():
        rnd.shuffle(l)
    orden = sorted(por_par, key=lambda p: -len(por_par[p]))
    sel = []
    while len(sel) < 15 and any(por_par.values()):
        for p in orden:
            if por_par[p] and len(sel) < 15:
                sel.append(por_par[p].pop())
    with open(
        f"{carpeta}/desacuerdos.csv", "w", encoding="utf-8", newline=""
    ) as f:
        w = csv.writer(f)
        w.writerow(
            [
                "n",
                "frase",
                "contexto",
                "fable",
                "fable_comprobable",
                "fable_motivo",
                "haiku",
                "haiku_comprobable",
                "haiku_motivo",
                "veredicto_humano",
            ]
        )
        for n in sel:
            x = por_n[n]
            w.writerow(
                [
                    n,
                    x["literal"],
                    x["contexto"][:400],
                    ref[n]["categoria"],
                    ref[n]["comprobable_oficial"],
                    ref[n]["motivo"],
                    hai[n]["categoria"],
                    hai[n]["comprobable_oficial"],
                    hai[n]["motivo"],
                    "",
                ]
            )
    print(
        "\n".join(L[:12])
        + f"\n… Haiku sin referencia (a revisar): {len(solo)} en "
        f"haiku_sin_referencia.csv · desacuerdos: {len(des)} (15 en "
        f"{carpeta}/desacuerdos.csv) · informe: "
        f"{carpeta}/informe_haiku.md"
    )


def revisar(a, m):
    carpeta = carpeta_de(a)
    ref = {r["n"]: r for r in jl(f"{carpeta}/referencia.jsonl")}
    por_n = {x["n"]: x for x in m}
    hai = (
        {r["n"]: r for r in jl(f"{carpeta}/resultados_haiku.jsonl")}
        if os.path.exists(f"{carpeta}/resultados_haiku.jsonl")
        else {}
    )
    rnd = random.Random(SEMILLA)
    por_c = collections.defaultdict(list)
    for n in ref:
        if n in por_n:
            por_c[ref[n]["categoria"]].append(n)
    for l in por_c.values():
        rnd.shuffle(l)
    sel = []
    claves = sorted(por_c, key=lambda c: -len(por_c[c]))
    # una de cada categoría por vuelta: todas quedan representadas
    while len(sel) < 50 and any(por_c.values()):
        for c in claves:
            if por_c[c] and len(sel) < 50:
                sel.append(por_c[c].pop())
    rnd.shuffle(sel)
    with open(
        f"{carpeta}/revision_50.csv", "w", encoding="utf-8", newline=""
    ) as f:
        w = csv.writer(f)
        w.writerow(
            [
                "n",
                "frase",
                "contexto_corto",
                "etiqueta_fable",
                "comprobable_fable",
                "motivo",
                "etiqueta_haiku",
                "comprobable_haiku",
                "revision",
            ]
        )
        for n in sel:
            x = por_n[n]
            w.writerow(
                [
                    n,
                    x["literal"],
                    x["contexto"][:300],
                    ref[n]["categoria"],
                    ref[n]["comprobable_oficial"],
                    ref[n]["motivo"],
                    hai.get(n, {}).get("categoria", ""),
                    hai.get(n, {}).get("comprobable_oficial", ""),
                    "",
                ]
            )
    print(
        f"{len(sel)} frases para revisar → {carpeta}/revision_50.csv "
        "(columna «revision» vacía: ok / la categoría correcta / "
        "comprobable sí-no)"
    )


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument(
        "--fase",
        choices=[
            "diseno",
            "haiku",
            "etiquetar",
            "comparar",
            "comparar2",
            "extraer",
            "informe_extraccion",
            "corpus",
            "exportar_corpus",
            "juez_politica",
            "informe_politica",
            "reentrenar",
            "ids_goteo",
        ],
    )
    ap.add_argument(
        "--modelo",
        choices=["haiku", "sonnet"],
        default="haiku",
        help="modelo de la fase de etiquetado con la guía",
    )
    ap.add_argument(
        "--fewshot",
        type=int,
        default=0,
        help="N ejemplos resueltos de Fable (sin las 50 del usuario) en el "
        "sistema cacheado",
    )
    ap.add_argument(
        "--guia",
        choices=["v1", "v2"],
        default="v1",
        help="v2 = más amplitud en prediccion, propuesta y opinion_mensaje",
    )
    ap.add_argument(
        "--ctx",
        type=int,
        choices=[8, 15],
        default=15,
        help="--fase extraer: contexto ±15 s o ±8 s (máx. ~300 caracteres)",
    )
    ap.add_argument(
        "--tramo",
        choices=["normales", "largas"],
        default="normales",
        help="--fase corpus: ≤70 palabras (±15 s) o >70 (extracción, ±8 s)",
    )
    ap.add_argument(
        "--paralelo",
        type=int,
        default=3,
        help="--fase corpus: lotes de la API a la vez",
    )
    ap.add_argument(
        "--max-lotes",
        type=int,
        help="--fase corpus: máximo de lotes nuevos en esta ejecución (para "
        "probar)",
    )
    ap.add_argument(
        "--sobre",
        choices=["todas", "diseno", "politica", "ejemplo7"],
        default="todas",
        help="frases a etiquetar: las 303 o solo las 80 del diseño",
    )
    ap.add_argument(
        "--orden-local",
        action="store_true",
        help="--fase corpus: envía primero lo más probable de ser "
        "comprobable (clasificador local)",
    )
    ap.add_argument(
        "--umbral-local",
        type=float,
        help="--fase corpus: no envía lo que el clasificador local da por "
        "menos de este P(comprobable); 0,10 deja fuera ~14 %% y pierde "
        "~1 %% de comprobables",
    )
    ap.add_argument(
        "--max-textos",
        type=int,
        help="--fase corpus: máximo de textos a enviar en esta ejecución",
    )
    ap.add_argument(
        "--dias",
        type=int,
        help="--fase corpus: solo piezas de los últimos N días",
    )
    ap.add_argument(
        "--goteo",
        action="store_true",
        help="--fase corpus: goteo diario = --dias 3 + orden local + tope "
        "de textos según --tope-dia (0,33 USD)",
    )
    ap.add_argument(
        "--tope-dia", type=float, help="USD diarios del goteo (0,33)"
    )
    ap.add_argument(
        "--max-ids",
        type=int,
        help="--fase ids_goteo: máximo de ids para fuentes",
    )
    ap.add_argument(
        "--salida",
        default="data/api/goteo/ids_fuentes.txt",
        help="--fase ids_goteo: fichero de ids",
    )
    ap.add_argument("--estimar", action="store_true")
    ap.add_argument("--construir", action="store_true")
    ap.add_argument("--revisar", action="store_true")
    ap.add_argument(
        "--contar",
        action="store_true",
        help="fichas reales de entrada (count_tokens, usa la clave, no "
        "gasta) y peor caso en USD",
    )
    ap.add_argument("--ids")
    ap.add_argument("--n", type=int, default=300)
    ap.add_argument("--tope", type=float)
    ap.add_argument("--dir")
    ap.add_argument("--max-salida", type=int, default=MAX_SALIDA)
    a = ap.parse_args()
    if not (a.fase or a.estimar or a.revisar):
        sys.exit("Indica --fase diseno|haiku|comparar, --estimar o --revisar")
    if a.fase in ("juez_politica", "informe_politica"):
        return (
            fase_juez(a) if a.fase == "juez_politica" else informe_politica(a)
        )
    # no usa la muestra de 303
    if a.fase in ("corpus", "exportar_corpus", "reentrenar", "ids_goteo"):
        return {
            "corpus": fase_corpus,
            "exportar_corpus": exportar_corpus,
            "reentrenar": fase_reentrenar,
            "ids_goteo": fase_ids_goteo,
        }[a.fase](a)
    m = cargar_muestra(a)
    if a.estimar:
        return estimar(a, m)
    if a.revisar:
        return revisar(a, m)
    if a.contar:
        return contar(a, m)
    if a.fase == "diseno":
        fase_diseno(a, m)
    elif a.fase in ("haiku", "etiquetar"):
        fase_haiku(a, m)
    elif a.fase == "comparar2":
        comparar2(a, m)
    elif a.fase == "juez_politica":
        fase_juez(a)
    elif a.fase == "informe_politica":
        informe_politica(a)
    elif a.fase == "corpus":
        fase_corpus(a)
    elif a.fase == "exportar_corpus":
        exportar_corpus(a)
    elif a.fase == "extraer":
        fase_extraer(a)
    elif a.fase == "informe_extraccion":
        informe_extraccion(a)
    else:
        comparar(a, m)


if __name__ == "__main__":
    main()
