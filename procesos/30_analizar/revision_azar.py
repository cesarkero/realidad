"""Revisión al azar de afirmaciones: lo identificado por las reglas locales y
por la API, frente al criterio de una persona.

Se monta dentro de procesos/30_analizar/etiquetar.py (solo red local). Rutas:
    /revision              página (procesos/30_analizar/revision.html)
    /rev/siguiente         una afirmación al azar, con contexto y las dos
                           etiquetas (JSON)
    /rev/respuesta (POST)  guarda la respuesta
    /rev/informe           precisión de reglas y de la API con intervalos
                           (JSON)
Respuestas: un JSONL (RESP; una línea por cambio; vale la última de cada
afirmación; veredicto null = retirada). Es voluntaria y puntual: no obliga a
nada. Cada respuesta es verificación humana (por: usuario); lo demás es
candidato.

Muestreo estratificado: estrato = (acuerdo/desacuerdo regla↔API) × categoría de
la API. Se elige el estrato con peso (3 si hay desacuerdo, 1 si no) /
(respuestas ya dadas + 1), y dentro de él una afirmación al azar aún no
respondida. Así cada respuesta informa más: se mira antes lo discutible y se
reparte entre categorías."""

import collections, csv, datetime, json, math, os, random, re, sqlite3
import threading

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
DB = os.path.join(RAIZ, "data", "realidad.sqlite")
CACHE = os.path.join(RAIZ, "data", "api", "clasificar_cache.jsonl")
ITEMS = os.path.join(RAIZ, "data", "api", "clasificar_2026-11-10", "corpus")
DIR = os.path.join(RAIZ, "data", "api", "revision_azar")
RESP = os.path.join(DIR, "respuestas.jsonl")
PAGINA = os.path.join(RAIZ, "procesos", "30_analizar", "revision.html")
# las reglas lo tratan como comprobable o por contrastar
SI = (
    "pendiente",
    "coincide",
    "no_coincide",
    "otra_magnitud",
    "sin_dato_oficial",
)
_lock = threading.Lock()
_pool = {"mtime": None, "datos": None}


def regla_cat(estado, nota, por):
    """Etiqueta corta de lo que dicen las reglas locales (para agrupar la
    precisión por categoría de regla)."""
    nota = nota or ""
    if estado == "pendiente":
        return "pendiente (ninguna regla lo descarta)"
    if estado == "descartada":
        m = re.match(r"Limpieza: ([^(·]+?)(?: · ([^(]+?))? *(?:\(|$)", nota)
        return "descartada: " + (
            (m.group(2) or m.group(1)).strip() if m else "limpieza"
        )
    if estado == "no_comprobable":
        m = re.match(r"Triaje: (?:sin serie oficial: )?([^:.«]+)", nota)
        return "no comprobable: " + (m.group(1).strip()[:48] if m else "triaje")
    return "contrastada: " + (por or "regla")


def construir():
    """Pool de textos etiquetados por la API (normales) unidos al estado
    actual de sus afirmaciones."""
    lit = {}
    for f in sorted(os.listdir(ITEMS)):
        if f.startswith("normales_") and f.endswith(".items.json"):
            for it in json.load(open(os.path.join(ITEMS, f), encoding="utf-8")):
                lit[it["clave"]] = (it["literal"], it["ids"])
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    est = {
        i: (e, n, p)
        for i, e, n, p in con.execute(
            "SELECT id, estado, nota_contraste, contrastado_por FROM "
            "afirmacion WHERE origen_tipo = 'transcripcion'"
        )
    }
    con.close()
    pool = {}
    for l in open(CACHE, encoding="utf-8"):
        d = json.loads(l)
        if d["tramo"] != "normales" or d["clave"] not in lit:
            continue
        r = d["res"]
        if r.get("comprobable_final") not in ("si", "no"):
            continue
        ids = [i for i in d["ids"] if i in est]
        if not ids:
            continue
        e, n, p = est[ids[0]]
        rb = int(e in SI)
        ab = int(r["comprobable_final"] == "si")
        celda = (
            "ambas sí"
            if rb and ab
            else "ambas no"
            if not rb and not ab
            else "regla sí · API no"
            if rb
            else "regla no · API sí"
        )
        pool[d["clave"]] = {
            "clave": d["clave"],
            "ids": ids,
            "api_cat": r["categoria"],
            "celda": celda,
            "estrato": f"{celda} · {r['categoria']}",
        }
    estratos = collections.defaultdict(list)
    for c, x in pool.items():
        estratos[x["estrato"]].append(c)
    return {"pool": pool, "estratos": estratos}


def datos():
    m = os.path.getmtime(CACHE)
    with _lock:
        if _pool["datos"] is None or _pool["mtime"] != m:
            _pool["datos"] = construir()
            _pool["mtime"] = m
        return _pool["datos"]


def respuestas():
    r = {}
    if os.path.exists(RESP):
        for l in open(RESP, encoding="utf-8"):
            try:
                d = json.loads(l)
                r[d["id"]] = d
            except Exception:
                pass
    return {k: v for k, v in r.items() if v.get("veredicto")}


def contexto(id_):
    """Programa, canal, fecha, quién habla y lo que se dice justo antes y
    después (segmentos de la transcripción)."""
    con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    try:
        r = con.execute(
            """SELECT a.literal, a.tipo, a.estado, a.nota_contraste,
                a.contrastado_por, a.quien_literal, a.t_inicio, a.origen_id,
                t.ruta_json, t.fuente_id
                FROM afirmacion a JOIN transcripcion t
                ON t.id = substr(a.origen_id, 1, instr(a.origen_id, '#') - 1)
                WHERE a.id = ?""",
            (id_,),
        ).fetchone()
        if not r:
            return None
        lit, tipo, estado, nota, por, quien, t0, origen, ruta, fid = r
        p = con.execute(
            "SELECT titulo, url, publicado_en, canal_id, tipo_pieza FROM "
            "pieza WHERE fuente_id = ?",
            (fid,),
        ).fetchone()
    finally:
        con.close()
    antes = despues = ""
    try:
        segs = json.load(open(ruta, encoding="utf-8")).get("segmentos", [])
        ini, fin = (int(v) for v in origen.split("#")[1].split("-"))
        antes = " ".join(
            g["texto"].strip() for g in segs[max(0, ini - 4) : ini]
        )[-420:]
        despues = " ".join(g["texto"].strip() for g in segs[fin + 1 : fin + 5])[
            :420
        ]
    except Exception:
        pass
    return {
        "id": id_,
        "literal": lit,
        "tipo": tipo,
        "estado": estado,
        "nota": nota or "",
        "por": por or "",
        "quien": quien or "",
        "t": t0,
        "programa": (p[0] if p else ""),
        "url": (p[1] if p else ""),
        "fecha": ((p[2] or "")[:10] if p else ""),
        "canal": (p[3] if p else ""),
        "tipo_pieza": (p[4] if p else ""),
        "antes": antes,
        "despues": despues,
    }


def siguiente(saltadas=()):
    D = datos()
    R = respuestas()
    hechas = collections.Counter()
    ya = set()
    for i, v in R.items():
        hechas[v.get("estrato")] += 1
        ya.add(v.get("clave"))
    ya |= set(saltadas)
    cand = []
    for e, cl in D["estratos"].items():
        libres = [c for c in cl if c not in ya]
        if libres:
            cand.append(
                (
                    e,
                    libres,
                    (3.0 if not e.startswith("ambas") else 1.0)
                    / (hechas[e] + 1),
                )
            )
    if not cand:
        return {"fin": True, "respondidas": len(R)}
    e, libres, _ = random.choices(cand, weights=[w for _, _, w in cand])[0]
    x = D["pool"][random.choice(libres)]
    c = contexto(x["ids"][0])
    if not c:
        return siguiente(tuple(saltadas) + (x["clave"],))
    api = api_de(x["clave"])
    c.update(
        {
            "clave": x["clave"],
            "estrato": e,
            "api": api,
            "regla": {
                "estado": c["estado"],
                "cat": regla_cat(c["estado"], c["nota"], c["por"]),
                "comprobable": c["estado"] in SI,
            },
            "repite": len(x["ids"]),
            "respondidas": len(R),
        }
    )
    return c


_api = {"m": None, "datos": {}}


def api_de(clave):
    m = os.path.getmtime(CACHE)
    if _api["m"] != m:
        d = {}
        for l in open(CACHE, encoding="utf-8"):
            r = json.loads(l)
            if r["tramo"] == "normales":
                d[r["clave"]] = r["res"]
        _api["datos"] = d
        _api["m"] = m
    r = _api["datos"].get(clave, {})
    return {
        "categoria": r.get("categoria"),
        "comprobable": r.get("comprobable_final") == "si",
        "motivo": r.get("motivo", ""),
    }


def guardar(d):
    os.makedirs(DIR, exist_ok=True)
    rec = {
        "id": d["id"],
        "clave": d.get("clave"),
        "estrato": d.get("estrato"),
        "veredicto": d.get("veredicto")
        if d.get("veredicto") in ("si", "no", "dudoso")
        else None,
        "nota": (d.get("nota") or "")[:1000],
        "regla": d.get("regla"),
        "api": d.get("api"),
        "en": datetime.datetime.now().isoformat(timespec="seconds"),
        "por": "usuario",
    }
    with _lock, open(RESP, "a", encoding="utf-8") as f:
        f.write(json.dumps(rec, ensure_ascii=False) + "\n")


def wilson(k, n, z=1.96):
    if n == 0:
        return None
    p = k / n
    d = 1 + z * z / n
    c = (p + z * z / (2 * n)) / d
    h = z * math.sqrt(p * (1 - p) / n + z * z / (4 * n * n)) / d
    return [round(p, 3), round(max(0, c - h), 3), round(min(1, c + h), 3)]


def informe():
    """Precisión (acuerdo con la persona, Wilson 95 %) de la API por
    categoría y de las reglas por categoría; global ponderado por
    estrato."""
    D = datos()
    R = respuestas()
    util = [v for v in R.values() if v["veredicto"] in ("si", "no")]
    out = {
        "respondidas": len(R),
        "utiles": len(util),
        "dudosas": sum(v["veredicto"] == "dudoso" for v in R.values()),
    }

    def grupo(clave):
        g = collections.defaultdict(lambda: [0, 0])
        for v in util:
            k = clave(v)
            if k is None:
                continue
            ok = (v["veredicto"] == "si") == bool(k[1])
            g[k[0]][0] += ok
            g[k[0]][1] += 1
        return sorted(
            (
                {"grupo": k, "n": n, "acuerdo": a, "precision": wilson(a, n)}
                for k, (a, n) in g.items()
            ),
            key=lambda x: -x["n"],
        )

    out["api_por_categoria"] = grupo(
        lambda v: (
            (v["api"]["categoria"], v["api"]["comprobable"])
            if v.get("api")
            else None
        )
    )
    out["reglas_por_categoria"] = grupo(
        lambda v: (
            (v["regla"]["cat"], v["regla"]["comprobable"])
            if v.get("regla")
            else None
        )
    )
    # global ponderado por el tamaño de cada estrato (solo estratos con
    # respuestas; cobertura = población que representan)
    tot = sum(len(c) for c in D["estratos"].values())
    for nombre, f in (
        ("api", lambda v: v["api"]["comprobable"]),
        ("reglas", lambda v: v["regla"]["comprobable"]),
    ):
        por = collections.defaultdict(lambda: [0, 0])
        for v in util:
            e = por[v["estrato"]]
            e[0] += (v["veredicto"] == "si") == bool(f(v))
            e[1] += 1
        W = sum(len(D["estratos"].get(e, [])) for e in por)
        p = (
            sum(
                len(D["estratos"].get(e, [])) * a / n
                for e, (a, n) in por.items()
            )
            / W
            if W
            else None
        )
        out[f"{nombre}_global"] = {
            "acuerdo_ponderado": round(p, 3) if p is not None else None,
            "cobertura": round(W / tot, 3) if tot else 0,
            "estratos_con_respuestas": len(por),
            "estratos": len(D["estratos"]),
        }
    # desacuerdos regla↔API: a quién da la razón la persona
    d = collections.Counter()
    for v in util:
        if v["regla"]["comprobable"] != v["api"]["comprobable"]:
            d[
                "da la razón a la API"
                if (v["veredicto"] == "si") == v["api"]["comprobable"]
                else "da la razón a la regla"
            ] += 1
    out["en_desacuerdo"] = dict(d)
    return out
