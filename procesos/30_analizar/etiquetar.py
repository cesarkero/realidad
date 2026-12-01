"""Página local para etiquetar a mano la muestra de mensajes de SOCIAL-LAB.

Sirve la página y la muestra, y guarda cada etiqueta en un JSONL de la carpeta
de clasificación (una línea por cambio; vale la última de cada mensaje). Monta
también la revisión al azar (revision_azar.py, /revision).

Uso:  python3 -I procesos/30_analizar/etiquetar.py [puerto]
      (por defecto ETIQUETAR_PUERTO). Unidad realidad-etiquetar, que desde el
      2026-11-30 solo arranca por nombre:
      bash procesos/90_mantener/arrancar_systemd.sh etiquetar

Solo escucha en WEB_IP_LAN y WEB_IP_WG (procesos/local.env.sh) y solo atiende
con Host = dirección:puerto propios (contra el «DNS rebinding»); los POST, solo
en JSON, desde la propia página y con un tope de tamaño (contra envíos desde
otra web)."""

import csv, json, sys, os, datetime, threading, sqlite3
from http.server import ThreadingHTTPServer, BaseHTTPRequestHandler

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
DIR = os.path.join(RAIZ, "fuentes", "BOTLAB", "clasificacion")
MUESTRA = os.path.join(DIR, "muestra_150.csv")
ETIQ = os.path.join(DIR, "etiquetas_usuario.jsonl")
PAGINA = os.path.join(RAIZ, "procesos", "30_analizar", "etiquetar.html")
DB = os.path.join(RAIZ, "data", "realidad.sqlite")
HOSTS_OK = set()  # dirección:puerto propios; los rellena el arranque
MAX_CUERPO = 64 * 1024
CSP = (
    "default-src 'self'; script-src 'self' 'unsafe-inline'; "
    "style-src 'self' 'unsafe-inline'; img-src 'self' data:"
)


def contexto(f):
    """Lo que rodea al mensaje, para leerlo como lo leyó quien respondía: el
    vídeo, el comentario al que responde y las respuestas anteriores del hilo.
    De X, el tuit al que responde (descargado con x_publicaciones)."""
    c = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
    try:
        if f["red"] == "x":
            r = c.execute(
                "SELECT url, tipo, responde_a, publicado_en FROM "
                "publicacion WHERE uri_red = ?",
                (f["id"],),
            ).fetchone()
            if not r:
                return {}
            d = {"url": r[0], "fecha": (r[3] or "")[:10]}
            if r[1] == "respuesta":
                p = c.execute(
                    "SELECT '@' || autor_red, texto FROM publicacion WHERE "
                    "uri_red = ?",
                    ("x:" + str(r[2]),),
                ).fetchone()
                if p:
                    d["padre"] = {"autor": p[0], "texto": p[1]}
                else:
                    d["nota"] = (
                        "responde a un tuit que X ya no devuelve (borrado o "
                        "protegido)"
                    )
            return d
        q = (
            "SELECT id, video_id, padre_id, publicado_en FROM yt_comentario "
            "WHERE "
        )
        r = (
            c.execute(q + "id = ?", (f["id"],)).fetchone()
            or c.execute(q + "texto = ?", (f["texto"],)).fetchone()
        )
        if not r:
            return {}
        id_, vid, padre, en = r
        v = c.execute(
            "SELECT titulo, canal_nombre, publicado_en FROM yt_video WHERE "
            "id = ?",
            (vid,),
        ).fetchone()
        d = {
            "url": f"https://www.youtube.com/watch?v={vid}&lc={id_}",
            "fecha": (en or "")[:10],
            "video": {"titulo": v[0], "canal": v[1], "fecha": (v[2] or "")[:10]}
            if v
            else None,
        }
        if padre:
            p = c.execute(
                "SELECT COALESCE(autor_nombre, autor_yt), texto FROM "
                "yt_comentario WHERE id = ?",
                (padre,),
            ).fetchone()
            d["padre"] = {"autor": p[0], "texto": p[1]} if p else None
            d["antes"] = [
                {"autor": a, "texto": t}
                for a, t in c.execute(
                    "SELECT a, texto FROM (SELECT COALESCE(autor_nombre, "
                    "autor_yt) a, texto, publicado_en FROM "
                    "yt_comentario WHERE padre_id = ? AND publicado_en "
                    "< ? "
                    "ORDER BY publicado_en DESC LIMIT 4) ORDER BY publicado_en",
                    (padre, en),
                )
            ]
        return d
    finally:
        c.close()


def etiquetas():
    e = {}
    if os.path.exists(ETIQ):
        for l in open(ETIQ, encoding="utf-8"):
            try:
                d = json.loads(l)
                e[d["id"]] = d
            except Exception:
                pass
    return e


def _revision():
    """Modo «revisión al azar» (procesos/30_analizar/revision_azar.py): se
    carga por ruta porque el servidor corre con python3 -I (sin la carpeta
    del script en sys.path)."""
    import importlib.util

    sp = importlib.util.spec_from_file_location(
        "revision_azar",
        os.path.join(RAIZ, "procesos", "30_analizar", "revision_azar.py"),
    )
    m = importlib.util.module_from_spec(sp)
    sp.loader.exec_module(m)
    return m


RA = _revision()


class H(BaseHTTPRequestHandler):
    def _env(self, cod, tipo, cuerpo):
        self.send_response(cod)
        self.send_header("Content-Type", tipo)
        self.send_header("X-Content-Type-Options", "nosniff")
        self.send_header("Content-Security-Policy", CSP)
        self.end_headers()
        self.wfile.write(cuerpo)

    def _host_ok(self):
        return self.headers.get("Host", "") in HOSTS_OK

    def _cuerpo(self):
        """JSON del POST, o None si no viene de la propia página, no es
        JSON o pasa del tope."""
        h = self.headers.get("Host", "")
        o = self.headers.get("Origin")
        if not self.headers.get("Content-Type", "").startswith(
            "application/json"
        ) or (o and o != f"http://{h}"):
            return None
        try:
            n = int(self.headers.get("Content-Length", ""))
            return (
                json.loads(self.rfile.read(n)) if 0 < n <= MAX_CUERPO else None
            )
        except ValueError:
            return None

    def do_GET(self):
        if not self._host_ok():
            return self._env(403, "text/plain", b"no")
        if self.path.split("?")[0] == "/revision":
            return self._env(
                200, "text/html; charset=utf-8", open(RA.PAGINA, "rb").read()
            )
        if self.path.startswith("/rev/siguiente"):
            from urllib.parse import urlparse, parse_qs

            sk = [
                x
                for x in parse_qs(urlparse(self.path).query)
                .get("saltadas", [""])[0]
                .split(",")
                if x
            ]
            return self._env(
                200,
                "application/json",
                json.dumps(RA.siguiente(sk), ensure_ascii=False).encode(),
            )
        if self.path == "/rev/informe":
            return self._env(
                200,
                "application/json",
                json.dumps(RA.informe(), ensure_ascii=False).encode(),
            )
        if self.path in ("/", "/index.html"):
            return self._env(
                200, "text/html; charset=utf-8", open(PAGINA, "rb").read()
            )
        if self.path == "/datos":
            filas = [
                {k: r[k] for k in ("n", "id", "red", "usuario", "texto")}
                for r in csv.DictReader(open(MUESTRA, encoding="utf-8"))
            ]
            for f in filas:
                f["ctx"] = contexto(f)
            # propuestas del asistente (asistente:claude, sin verificar): se
            # muestran aparte y nunca se guardan como del usuario; en los casos
            # que no ve claros no propone nada
            ra = os.path.join(DIR, "etiquetas_asistente.jsonl")
            A = (
                {
                    d["id"]: d
                    for d in map(json.loads, open(ra, encoding="utf-8"))
                }
                if os.path.exists(ra)
                else {}
            )
            CAMPOS = (
                "tono",
                "valoracion",
                "violencia",
                "ironia",
                "ataque",
                "bando",
                "agita",
                "discrimina",
            )
            # fuera de ámbito (modelo/botlab/videos_fuera.csv): no cuentan en la
            # medición
            rf = os.path.join(RAIZ, "modelo", "botlab", "videos_fuera.csv")
            fv = (
                [
                    r["video_id"]
                    for r in csv.DictReader(open(rf, encoding="utf-8"))
                ]
                if os.path.exists(rf)
                else []
            )
            c = sqlite3.connect(f"file:{DB}?mode=ro", uri=True)
            fuera = {
                i
                for (i,) in c.execute(
                    "SELECT id FROM yt_comentario WHERE video_id IN (SELECT "
                    "value FROM json_each(?))",
                    (json.dumps(fv),),
                )
            }
            c.close()
            for f in filas:
                f["fuera"] = f["id"] in fuera
            for f in filas:
                a = A.get(f["id"], {})
                f["duda"] = bool(a.get("duda"))
                # en sus dudas solo propone los campos nuevos (agita,
                # discrimina), que no eran la duda
                f["propuesta"] = {
                    k: a[k]
                    for k in (CAMPOS[-2:] if f["duda"] else CAMPOS)
                    if a.get(k)
                }
            # mismo texto, mismas etiquetas: los mensajes de control repiten
            # mensajes reales; lo que se etiqueta en uno vale para el otro si
            # este no tiene etiqueta propia
            et = etiquetas()
            gemelos = {}
            for f in filas:
                gemelos.setdefault(" ".join(f["texto"].split()), []).append(
                    f["id"]
                )
            for ids in gemelos.values():
                con = [i for i in ids if i in et]
                for i in ids:
                    if i not in et and con:
                        et[i] = {**et[con[0]], "id": i}
            return self._env(
                200,
                "application/json",
                json.dumps(
                    {"filas": filas, "etiquetas": et}, ensure_ascii=False
                ).encode(),
            )
        self._env(404, "text/plain", b"no")

    def do_POST(self):
        if not self._host_ok():
            return self._env(403, "text/plain", b"no")
        if self.path not in ("/rev/respuesta", "/etiqueta"):
            return self._env(404, "text/plain", b"no")
        d = self._cuerpo()
        if not isinstance(d, dict):
            return self._env(400, "text/plain", b"envio no valido")
        if self.path == "/rev/respuesta":
            RA.guardar(d)
            return self._env(200, "application/json", b'{"ok":true}')
        d = {
            k: d.get(k)
            for k in (
                "id",
                "tono",
                "valoracion",
                "violencia",
                "ironia",
                "ataque",
                "bando",
                "agita",
                "discrimina",
                "nota",
            )
        }
        d["en"] = datetime.datetime.now().isoformat(timespec="seconds")
        d["por"] = "usuario"
        with open(ETIQ, "a", encoding="utf-8") as f:
            f.write(json.dumps(d, ensure_ascii=False) + "\n")
        self._env(200, "application/json", b'{"ok":true}')

    def log_message(self, *a):
        pass


if __name__ == "__main__":
    # direcciones y puerto de este equipo: procesos/local.env.sh
    sys.path.insert(0, os.path.join(RAIZ, "procesos"))
    from local_env import local

    puerto = (
        int(sys.argv[1])
        if len(sys.argv) > 1
        else int(local("ETIQUETAR_PUERTO", "8002"))
    )
    ips = [
        x for x in (local("WEB_IP_WG"), local("WEB_IP_LAN", "127.0.0.1")) if x
    ]
    HOSTS_OK.update(f"{ip}:{puerto}" for ip in ips)
    for ip in ips:
        threading.Thread(
            target=ThreadingHTTPServer((ip, puerto), H).serve_forever
        ).start()
