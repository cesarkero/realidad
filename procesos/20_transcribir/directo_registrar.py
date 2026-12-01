#!/usr/bin/env python3
"""Registra un directo terminado en la base como contenido normal (2026-11-13,
asistente:claude).

fuente (sha256 del audio archivado, ruta local) + pieza en estado 'capturada':
la cola de medios (procesar.R, PENDIENTES) la transcribe con voces y HECHOS la
exporta como ficha normal, sin volver a descargar. Encargo manual: revisado_por
= 'asistente:claude (directo ...)' (no 'auto:'), así va delante en la cola.
Escritura: una transacción corta con timeout, idempotente (misma url = misma
pieza).

Uso:  python3 -I procesos/20_transcribir/directo_registrar.py <id_directo> [...]
      (también lo llama directo_vivo.py al terminar)
Deshacer: ver notas/plan_medios.md (2026-11-13, registro de directos)."""

import hashlib, json, os, re, sqlite3, sys, time
from datetime import datetime, timezone

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
DB = os.path.join(RAIZ, "data", "realidad.sqlite")
VIVO = os.path.join(RAIZ, "fuentes", "MEDIOS", "vivo")
MIN_S = 15 * 60  # menos de 15 min: cortado o prueba, no se registra
CANAL = "rne_radio1_directo"
ENTE_RTVE = "ent_60c19e5d16e1064a"
AUTOR = "asistente:claude"
DESTINOS = [
    os.path.join(RAIZ, "web", "datos", "hechos", "vivo"),
    os.path.join(RAIZ, "web", "_site", "datos", "hechos", "vivo"),
    os.path.join(VIVO, "pagina"),
]


def _utc(ts_local):
    return (
        datetime.fromisoformat(ts_local)
        .astimezone(timezone.utc)
        .strftime("%Y-%m-%dT%H:%M:%SZ")
    )


def _ahora():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _id(prefijo, semilla):
    return prefijo + "_" + hashlib.sha256(semilla.encode()).hexdigest()[:16]


def registrar(did, forzar=False):
    d = os.path.join(VIVO, did)
    j = json.load(open(os.path.join(d, f"{did}.json"), encoding="utf-8"))
    a = j.get("audio") or {}
    full = os.path.join(RAIZ, a.get("archivo", ""))
    if not (j.get("terminada") and a.get("sha256") and os.path.exists(full)):
        raise SystemExit(f"{did}: sin audio archivado completo")
    if a.get("duracion_s", 0) < MIN_S and not forzar:
        raise SystemExit(
            f"{did}: {a.get('duracion_s'):.0f} s < {MIN_S} s (cortado): no "
            "se registra"
        )
    h = hashlib.sha256()
    with open(full, "rb") as f:
        for b in iter(lambda: f.read(1 << 20), b""):
            h.update(b)
    if h.hexdigest() != a["sha256"]:
        raise SystemExit(
            f"{did}: el sha256 del audio no coincide con el del JSON"
        )
    # hora local de España, sin zona
    ini = j["inicio"]
    pub = _utc(ini)
    prog = (
        re.sub(
            r"\s*\((programa )?por confirmar\)|\s*\(franja[^)]*\)",
            "",
            j.get("programa") or "",
        ).strip()
        or "Emisión"
    )
    loc = ini[:16].replace("T", " ")
    titulo = (
        f"{j.get('emisora', 'Radio Nacional (Radio 1, RNE)')} en "
        f"directo · {prog} · {loc}"
    )
    url = f"{j['url_flujo']}?directo={ini[:16].replace('-', '').replace(':', '').replace('T', 'T')}"
    ahora = _ahora()
    fid, pid = (
        _id("fue", "directo" + a["sha256"]),
        _id("pie", "directo" + a["sha256"]),
    )
    notas = (
        "Directo archivado por captura propia del flujo HLS público de RNE "
        "(sin YouTube), copia original .ts con sha256; "
        f"hora de inicio local {ini}. Candidato: transcripción automática, "
        "sin verificar; la hora del flujo respecto al reloj no está "
        "verificada. "
        f"Analizado en vivo con {j.get('version_reglas', '')[:12]} ({did})."
    )
    con = sqlite3.connect(DB, timeout=60)
    try:
        con.execute("PRAGMA busy_timeout = 60000")
        con.execute("BEGIN IMMEDIATE")
        p = con.execute("SELECT id FROM pieza WHERE url = ?", (url,)).fetchone()
        if p:
            con.execute("ROLLBACK")
            return p[0], url, False
        if not con.execute(
            "SELECT 1 FROM canal WHERE id = ?", (CANAL,)
        ).fetchone():
            con.execute(
                "INSERT INTO canal (id, plataforma, nombre, url, url_feed, "
                "origen_id, ente_id, propio, comprobado_via, estado, "
                "notas, sincronizado_en)"
                " VALUES (?,?,?,?,?,?,?,?,?,?,?,?)",
                (
                    CANAL,
                    "web",
                    "Radio 1 (RNE) en directo (captura propia)",
                    "https://www.rtve.es/play/radio/",
                    None,
                    None,
                    ENTE_RTVE,
                    0,
                    "https://www.rtve.es/play/radio/",
                    "activo",
                    "Directos grabados del flujo HLS público de RNE "
                    "(procesos/20_transcribir/directo_vivo.py); sin "
                    "feed.",
                    ahora,
                ),
            )
        con.execute(
            "INSERT INTO fuente (id, tipo, titulo, medio_id, url_original, "
            "fecha_publicacion, fecha_captura, sha256, ruta_archivo,"
            " descubierto_via, notas, es_ejemplo, creado_por, creado_en) "
            "VALUES (?,?,?,?,?,?,?,?,?,?,?,0,?,?)",
            (
                fid,
                "audio",
                titulo,
                ENTE_RTVE,
                url,
                pub,
                _utc(j["actualizado"]),
                a["sha256"],
                os.path.abspath(full),
                "canal:" + CANAL,
                notas,
                AUTOR,
                ahora,
            ),
        )
        con.execute(
            "INSERT INTO pieza (id, canal_id, url, titulo, publicado_en, "
            "duracion_s, tipo_pieza, regla_tipo, estado, fuente_id,"
            " descubierto_en, revisado_por, revisado_en) VALUES (?,?,?,?,?,"
            "?,?,?,?,?,?,?,?)",
            (
                pid,
                CANAL,
                url,
                titulo,
                pub,
                int(a.get("duracion_s", 0)),
                "programa",
                "asistente:claude directo-v1",
                "capturada",
                fid,
                ahora,
                f"{AUTOR} (directo {ahora[:10]})",
                ahora,
            ),
        )
        for tabla, rid, dat in (
            ("fuente", fid, {"sha256": a["sha256"], "directo": did}),
            ("pieza", pid, {"fuente_id": fid, "directo": did}),
        ):
            con.execute(
                "INSERT INTO historial (id, tabla, registro_id, accion, "
                "datos, usuario, momento) VALUES (?,?,?,?,?,?,?)",
                (
                    _id("his", tabla + rid + ahora),
                    tabla,
                    rid,
                    "alta",
                    json.dumps(dat),
                    AUTOR,
                    ahora,
                ),
            )
        con.execute("COMMIT")
    except Exception:
        try:
            con.execute("ROLLBACK")
        except sqlite3.Error:
            pass
        raise
    finally:
        con.close()
    return pid, url, True


def anotar_json(did, pid, url):
    """Escribe pieza y url en el JSON vivo (todas las copias), de forma
    atómica."""
    rutas = [os.path.join(x, f"{did}.json") for x in DESTINOS] + [
        os.path.join(VIVO, did, f"{did}.json")
    ]
    for r in rutas:
        if not os.path.exists(r):
            continue
        j = json.load(open(r, encoding="utf-8"))
        j["pieza"] = pid
        j["url"] = url
        tmp = r + ".tmp"
        open(tmp, "w", encoding="utf-8").write(
            json.dumps(j, ensure_ascii=False)
        )
        os.replace(tmp, r)


if __name__ == "__main__":
    for did in sys.argv[1:]:
        pid, url, nueva = registrar(did)
        anotar_json(did, pid, url)
        print(did, "->", pid, "nueva" if nueva else "ya estaba", url)
