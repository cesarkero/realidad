"""Retranscripción en vast.ai con varias máquinas: orquestador de la cola remota
(asistente:claude, 2026-11-11).

Solo mediante el lanzador (toma la clave sin que nadie la lea):
    procesos/20_transcribir/vast_lanzar.sh \\
        procesos/20_transcribir/vast_rehacer.py --buscar
        (ofertas y $ por hora de audio; sin gasto)
    procesos/20_transcribir/vast_lanzar.sh \\
        procesos/20_transcribir/vast_rehacer.py --maquinas 4 --tope-usd 8 \\
        --tope-horas 12 --fondo
(topes máximos: 8 $, 12 h y 4 máquinas). Y, en paralelo, quien elige las
fuentes y las carga en la base (mismas reservas que los trabajadores locales):
    systemd-run --user --collect --unit=realidad-tarea-rehacer-vast \\
        procesos/20_transcribir/rehacer_vast.sh v1

Cómo encaja (procesos/20_transcribir/rehacer_vast.R + este script):
- R elige las fuentes de la misma lista y con las mismas reservas
  (data/.rehacer_reservas/<fuente>, con su PID)
que procesos/20_transcribir/rehacer_asr.R, calcula las rutas EXACTAS que usaría
.rehacer_gpu_lanzar() y deja un trabajo en data/vast/cola/<fuente>.json. Este
script lo toma (rename a cola/en_curso/), lo procesa en una máquina y deja
<audio>.large-v3-turbo.rAAAAMMDD.transcripcion[.voces].json y el «.fin» («0
segundos») donde los dejaría el local. R los carga con
transcripcion_rehacer(previo = g): el mismo camino.
- Si una máquina falla, se destruye y sus trabajos vuelven a cola/ (pendientes)
  para otra máquina.
Un trabajo que falla dos veces se da por fallido («.fin» con código 1): R lo
anota y suelta la reserva.
- En cada máquina, el mismo servidor ASR que en local
  (procesos/20_transcribir/asr_servidor.py, carriles whisper y voces en
procesos separados): Whisper de una fuente solapado con las voces de la
anterior, y 3 ranuras por máquina para que la subida del siguiente audio vaya
mientras se procesa el actual.

Seguridad y gasto:
- Tope global en $ (obligatorio): se compara con el MAYOR de (a) la suma del $/h
  real de cada instancia
(el de la instancia, con disco) por sus horas, más el tráfico estimado, y (b) lo
FACTURADO por vast a las instancias de este lote (API de facturas: GPU, disco,
bajada y subida). La bajada del crédito de la cuenta ya no cuenta para el tope
(mezclaba otros procesos), pero con el crédito por debajo de --piso-credito deja
de aceptar. Con el gasto + lo que costaría acabar lo en curso por encima del
tope, deja de aceptar; con el tope pasado, destruye todo ya. Tope de horas igual
(a +15 min, destrucción).
- Toda instancia se destruye en finally (también ante error, Ctrl+C o SIGTERM) y
  se comprueba.
procesos/20_transcribir/vast_vigilante.py corre aparte (lo arranca este script)
y destruye cualquier instancia «realidad-*» que pase su tope, lleve más de 20
min sin trabajo o se quede sin orquestador vivo.
- Parada: touch procesos/PARAR_VAST (deja de aceptar, acaba lo en curso,
  destruye y sale)
touch procesos/PARAR_VAST_YA (destruye ya; lo en curso vuelve a la cola de R).
- A las máquinas solo van audio público, procesos/20_transcribir/transcribir.py,
  procesos/20_transcribir/diarizar.py, procesos/20_transcribir/asr_servidor.py y
  los pesos
de pyannote. Nunca la clave de vast, .env, tokens ni la base.
- Registro: data/vast/rehacer.log (con --fondo, pasa por un filtro que tapa la
  clave) · instancias en
data/vast/instancias.csv · latido en data/vast/cola/.latido (lo leen R, el
vigilante y el monitor).

Controles antes de cargar nada (requisito del usuario, 2026-11-11;
procesos/20_transcribir/vast_validar.py, registro data/vast/control.csv):
- Recepción aislada: los dos JSON se traen por nombre (nunca carpetas) a
  data/vast/salidas/<fuente>/ y solo pasan a
su sitio definitivo (y R los carga) tras validarlos: esquema, tiempos,
coherencia de voces, ≤ 5 MB por hora de audio y texto sin HTML, scripts ni
caracteres de control. Si falla: se descarta («.fin» código 2), la fuente vuelve
a la lista y se anota; dos fallos en una máquina la destruyen.
- Comprobación al azar: la primera pieza de cada máquina siempre y una al azar
  de cada 20 siguientes se repiten en
local y se exige ≥ 98 % de parecido de texto. Hasta que pase la primera, lo de
esa máquina se retiene en salidas/. Regla de mayoría (2026-11-11): si una
comprobación falla, esa pieza se aparta (no se carga) y se comprueban 3 piezas
más de esa máquina de OTRO tipo de audio (otro canal); mientras, lo suyo se
retiene. Solo si falla la mayoría (2 de 3) se condena: la máquina se destruye,
lo retenido se aparta y lo ya cargado se revierte
(procesos/20_transcribir/vast_control.R revertir <instancia>; marca
data/vast/condenadas/<instancia>/CONDENADA, que R mira antes de cargar). Todo lo
apartado o revertido se guarda (JSON + meta.json) en condenadas/<instancia>/.
- Origen: <voces>.vast.json lleva instancia, GPU, validación y comprobación; R
  lo pasa al historial («origen_vast»).
Seguridad (revisión del 2026-11-11): ssh/scp con -F /dev/null, IdentitiesOnly,
sin reenvío y known_hosts por instancia; subprocesos sin la clave; shlex.quote
en lo remoto; versiones fijadas; autodestrucción en la máquina con temporizador
(tope de horas + 30 min) por si este ordenador se cae."""

import argparse, csv, datetime, glob, hashlib, json, os, queue, random, re
import shlex, shutil, signal, subprocess, sys, threading, time
import urllib.error, urllib.request

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
# noqa: E402  (instalación, entorno y modelo: lo mismo que el lote probado)
import vast_lote as VL
import vast_validar as VV  # noqa: E402  (controles de lo recibido)

BASE = "https://console.vast.ai/api"
UA = "realidad-proyecto/0.1 (investigacion)"
CLAVE_SSH = VL.CLAVE_SSH  # VAST_SSH_KEY (procesos/local.env.sh)
DIR_VAST = os.path.join(RAIZ, "data", "vast")
COLA = os.path.join(DIR_VAST, "cola")
EN_CURSO = os.path.join(COLA, "en_curso")
LATIDO = os.path.join(COLA, ".latido")
LATIDOS_MAQ = os.path.join(DIR_VAST, "latido")
KNOWN = os.path.join(DIR_VAST, "ssh")
REGISTRO = os.path.join(DIR_VAST, "instancias.csv")
PARAR = os.path.join(RAIZ, "procesos", "PARAR_VAST")
PARAR_YA = os.path.join(RAIZ, "procesos", "PARAR_VAST_YA")
ETIQUETA = "realidad-rehacer"
IMAGEN = VL.IMAGEN
SALIDAS = os.path.join(DIR_VAST, "salidas")
CONDENADAS = os.path.join(DIR_VAST, "condenadas")
RE_FUENTE = re.compile(r"^fue_[0-9a-f]{8,32}$")
RE_NOMBRE = re.compile(r"^[A-Za-z0-9._-]{1,200}$")
CADA = 20  # una comprobación al azar por cada 20 piezas (y la primera siempre)
# comprobaciones de más tras un fallo; se condena si falla la mayoría (2 de 3)
EXTRA = 3
DISCO = 30
# torch cu128 + librerías nvidia + Whisper turbo, bajados por la máquina
GB_PREPARACION = 7.0
MB_POR_HORA = 13.0  # audio subido (~11 MB/h) + JSON de vuelta (~1,7 MB/h)
# $/GB (= 5 $/TB): ofertas con tráfico más caro, descartadas
MAX_TRAFICO = 0.005

# Horas de audio por hora de reloj con el servidor ASR (whisper y voces
# solapados, paso 0,2, 3 ranuras), por GPU. MEDIDO el 2026-11-11 (primera hora,
# fuentes de 30–235 min): A4000 33,5 y 34,4 · 4070S Ti 32,3 · 4080S 34,4. Las
# GPU rápidas NO van más deprisa: el techo lo pone la CPU del host
# (decodificación, VAD, Whisper con marcas de palabra), no la GPU. Por eso se
# elige por $/h: la A4000 (0,092 $/h) sale a la mitad que la 4080S. El resto,
# supuesto igual (~33) salvo las más lentas; la velocidad real se registra por
# máquina.
VELOCIDAD = {
    "RTX A4000": 33,
    "RTX 4060 Ti": 32,
    "RTX 5060 Ti": 33,
    "RTX 3080": 33,
    "RTX 3080 Ti": 33,
    "RTX 3090": 33,
    "RTX 3090 Ti": 33,
    "RTX A4500": 33,
    "RTX A5000": 33,
    "RTX 4070": 33,
    "RTX 4070S": 33,
    "RTX 4070 Ti": 33,
    "RTX 4070S Ti": 32,
    "RTX 5070": 33,
    "RTX 5070 Ti": 33,
    "RTX 4080": 34,
    "RTX 4080S": 34,
    "RTX 5080": 34,
    "RTX 4090": 35,
    "RTX 5090": 35,
    "RTX A6000": 33,
    "Tesla V100": 25,
    "Q RTX 6000": 22,
    "L4": 20,
}
CUDA_MIN = {
    "RTX 5060 Ti": 12.8,
    "RTX 5070": 12.8,
    "RTX 5070 Ti": 12.8,
    "RTX 5080": 12.8,
    "RTX 5090": 12.8,
}

_log_lock = threading.Lock()


def canal(p):
    """Tipo de audio aproximado de una pieza: el canal (carpeta de
    fuentes/MEDIOS/<canal>/)."""
    return os.path.basename(os.path.dirname(p["t"]["audio"]))


# en vast_lote.py desde el 2026-11-25 (también lo usa el lote suelto)
orden_autodestruccion = VL.orden_autodestruccion


def log(*a):
    with _log_lock:
        print(
            datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            *a,
            flush=True,
        )


def api(metodo, ruta, cuerpo=None, intentos=5):
    k = os.environ.get("VAST_AI_API_KEY")
    if not k:
        sys.exit(
            "Falta VAST_AI_API_KEY: lanza con "
            "procesos/20_transcribir/vast_lanzar.sh"
        )
    datos = json.dumps(cuerpo).encode() if cuerpo is not None else None
    for n in range(intentos):
        r = urllib.request.Request(
            BASE + ruta,
            data=datos,
            method=metodo,
            headers={
                "Authorization": f"Bearer {k}",
                "User-Agent": UA,
                "Accept": "application/json",
                "Content-Type": "application/json",
            },
        )
        try:
            with urllib.request.urlopen(r, timeout=60) as f:
                t = f.read().decode()
            return json.loads(t) if t.strip() else {}
        except urllib.error.HTTPError as e:
            cuerpo_e = e.read()[:300].decode(errors="replace")
            if e.code in (429, 500, 502, 503, 504) and n < intentos - 1:
                time.sleep(3 * (n + 1) + random.random() * 3)
                continue
            raise RuntimeError(f"HTTP {e.code} en {ruta}: {cuerpo_e}")
        except (urllib.error.URLError, TimeoutError, ConnectionError) as e:
            if n < intentos - 1:
                time.sleep(5 * (n + 1))
                continue
            raise RuntimeError(f"red en {ruta}: {e}")


def instancias():
    return api("GET", "/v1/instances/").get("instances", [])


def credito():
    return float(api("GET", "/v0/users/current/").get("credit") or 0)


def cargos(ids, desde):
    """Suma de los cargos reales (GPU, disco, bajada y subida) de esas
    instancias, de la API de facturas de vast. Así el tope no cuenta lo que
    gasten otros procesos de la misma cuenta."""
    import urllib.parse

    q = urllib.parse.urlencode(
        {"inc_charges": "true", "start_date": int(desde) - 86400}
    )
    tot = 0.0
    for x in api("GET", f"/v0/users/me/invoices/?{q}").get("invoices", []):
        if (
            isinstance(x, dict)
            and x.get("type") == "charge"
            and x.get("instance_id") in ids
        ):
            tot += float(x.get("amount") or 0)
    return tot


# ---------------------------------------------------------------- ofertas
def ofertas(max_dph, min_ram_gb=16, n=200):
    q = {
        "limit": n,
        "type": "ondemand",
        "verified": {"eq": True},
        "rentable": {"eq": True},
        "num_gpus": {"eq": 1},
        # torch cu128 va con drivers 12.4+ (compatibilidad menor)
        "gpu_ram": {"gte": min_ram_gb * 1000},
        "reliability": {"gte": 0.995},
        "cuda_max_good": {"gte": 12.4},
        "disk_space": {"gte": DISCO},
        "dph_total": {"lte": max_dph},
        "cpu_cores_effective": {"gte": 6},
        "inet_down": {"gte": 200},
        "inet_up": {"gte": 100},
        "allocated_storage": DISCO,
        "order": [["dph_total", "asc"]],
        # tráfico: fuera las de más de 5 $/TB (hay anfitriones que cobran mucho
        # más)
        "inet_down_cost": {"lte": MAX_TRAFICO},
        "inet_up_cost": {"lte": MAX_TRAFICO},
    }
    res = []
    for o in api("POST", "/v0/bundles/", q).get("offers", []):
        # decisión jurídica 11: solo EEE
        if not VL.en_eee(o):
            continue
        g = o.get("gpu_name") or ""
        v = VELOCIDAD.get(g)
        if not v or (o.get("cuda_max_good") or 0) < CUDA_MIN.get(g, 12.4):
            continue
        if (o.get("inet_down_cost") or 0) > MAX_TRAFICO or (
            o.get("inet_up_cost") or 0
        ) > MAX_TRAFICO:
            continue
        dph = real_dph(o)
        bajada = o.get("inet_down_cost") or 0
        subida = o.get("inet_up_cost") or 0
        o["_v"] = v
        o["_dph"] = dph
        # $ por hora de audio
        o["_usd_h"] = dph / v + (bajada + subida) * MB_POR_HORA / 1000
        # ~4–5 min de arranque e instalación
        o["_prep"] = dph * 0.08 + bajada * GB_PREPARACION
        res.append(o)
    # preparación repartida en ~300 h
    return sorted(res, key=lambda o: o["_usd_h"] + o["_prep"] / 300)


def real_dph(o):
    """$/h de la instancia con disco: la oferta de bundles ya lo trae con
    allocated_storage; si no, se suma."""
    base = o.get("dph_total") or 0
    alm = (o.get("storage_cost") or 0) * DISCO / (30 * 24)
    return max(base, (o.get("dph_base") or base) + alm)


def describir(o):
    return (
        f"{o['id']} · {o.get('gpu_name')} "
        f"{round((o.get('gpu_ram') or 0) / 1024)} GB · {o['_dph']:.3f} "
        "$/h real "
        f"(oferta {o.get('dph_total') or 0:.3f}, base "
        f"{o.get('dph_base') or 0:.3f}, disco "
        f"{o.get('storage_cost') or 0:.3f} $/GB/mes) · "
        f"~{o['_v']} h/h → {1000 * o['_usd_h']:.2f} $/1000 h audio · prep "
        f"{o['_prep']:.3f} $ · "
        "tráfico "
        f"{1000 * (o.get('inet_down_cost') or 0):.1f}/{1000 * (o.get('inet_up_cost') or 0):.1f} "
        "$/TB · "
        f"fiab {o.get('reliability', 0):.4f} · "
        f"{o.get('cpu_cores_effective', 0):.0f} CPU · "
        f"{o.get('inet_down', 0):.0f}/{o.get('inet_up', 0):.0f} Mb/s · "
        f"{o.get('geolocation')} · máq {o.get('machine_id')}"
    )


# ---------------------------------------------------------------- registro
_reg_lock = threading.Lock()


def apuntar(i, dph, tope_usd, tope_h, estado, extra=""):
    with _reg_lock:
        os.makedirs(DIR_VAST, exist_ok=True)
        nuevo = not os.path.exists(REGISTRO)
        with open(REGISTRO, "a", newline="") as f:
            w = csv.writer(f)
            if nuevo:
                w.writerow(
                    ["id", "momento", "dph", "tope_usd", "tope_horas", "estado"]
                )
            w.writerow(
                [
                    i,
                    datetime.datetime.now().isoformat(timespec="seconds"),
                    dph,
                    tope_usd,
                    tope_h,
                    estado + (f" · {extra}" if extra else ""),
                ]
            )


def tocar(i):
    os.makedirs(LATIDOS_MAQ, exist_ok=True)
    p = os.path.join(LATIDOS_MAQ, str(i))
    with open(p, "a"):
        os.utime(p, None)


# ----------- cola de trabajos (la llena procesos/20_transcribir/rehacer_vast.R)
_cola_lock = threading.Lock()


def pendientes():
    return sorted(
        glob.glob(os.path.join(COLA, "fue_*.json")),
        key=lambda p: (os.path.getmtime(p), p),
    )


def tomar():
    """Toma el trabajo pendiente más antiguo (rename atómico a en_curso/).
    None si no hay."""
    with _cola_lock:
        for p in pendientes():
            dst = os.path.join(EN_CURSO, os.path.basename(p))
            try:
                os.rename(p, dst)
            except OSError:
                continue  # R lo retiró o lo tomó otro
            try:
                t = json.load(open(dst, encoding="utf-8")) | {"_ruta": dst}
                if (
                    not RE_FUENTE.match(str(t.get("fuente")))
                    or not RE_NOMBRE.match(os.path.basename(t["audio"]))
                    or not os.path.isfile(t["audio"])
                    or not all(
                        os.path.realpath(t[k]).startswith(RAIZ + os.sep)
                        for k in ("audio", "sal", "voces", "fin")
                    )
                ):
                    raise ValueError("campos no válidos")
                return t
            except Exception as e:
                log("trabajo ilegible", dst, e)
                os.replace(dst, dst + ".malo")
    return None


def devolver(t):
    """Vuelve a pendientes (otra máquina lo hará). Si R lo retiró (no
    existe), nada."""
    try:
        os.rename(t["_ruta"], os.path.join(COLA, os.path.basename(t["_ruta"])))
        log(f"devuelto a la cola: {t['fuente']}")
    except OSError:
        pass


def escribir_fin(t, codigo, segundos):
    tmp = t["fin"] + ".vtmp"
    with open(tmp, "w") as f:
        f.write(f"{codigo} {int(segundos)}\n")
    os.replace(tmp, t["fin"])


# ---------------------------------------------------------------- gasto global
class Gasto:
    def __init__(self, tope, tope_h):
        self.tope, self.tope_h = tope, tope_h
        self.t0 = time.time()
        self.credito0 = credito()
        self.credito = self.credito0
        self.facturado = 0.0
        self.maquinas = {}  # id -> dict(dph, desde, hasta, bajada, subida, gb)
        self.lock = threading.Lock()

    def alta(self, i, dph, bajada, subida):
        with self.lock:
            self.maquinas[i] = {
                "dph": dph,
                "desde": time.time(),
                "hasta": None,
                "bajada": bajada,
                "subida": subida,
                "gb": GB_PREPARACION,
            }

    def precio(self, i, dph):
        with self.lock:
            if i in self.maquinas and dph:
                self.maquinas[i]["dph"] = max(self.maquinas[i]["dph"], dph)

    def trafico(self, i, mb):
        with self.lock:
            if i in self.maquinas:
                self.maquinas[i]["gb"] += mb / 1000

    def baja(self, i):
        with self.lock:
            if i in self.maquinas and not self.maquinas[i]["hasta"]:
                self.maquinas[i]["hasta"] = time.time()

    def estimado(self):
        with self.lock:
            ahora = time.time()
            # preparación y audio entran en la máquina (bajada); los JSON salen
            # (subida, ~1,7 MB/h: se cuenta como bajada)
            return sum(
                m["dph"] * ((m["hasta"] or ahora) - m["desde"]) / 3600
                + m["gb"] * max(m["bajada"], m["subida"])
                for m in self.maquinas.values()
            )

    def por_hora(self):
        with self.lock:
            return sum(
                m["dph"] for m in self.maquinas.values() if not m["hasta"]
            )

    def actualizar_credito(self):
        try:
            self.credito = credito()
        except Exception as e:
            log("crédito: no se pudo leer:", e)
        try:
            with self.lock:
                ids = set(self.maquinas)
            if ids:
                self.facturado = cargos(ids, self.t0)
        except Exception as e:
            log("cargos: no se pudieron leer:", e)

    def gastado(self):
        """Lo mayor entre lo estimado y lo facturado por vast a las
        instancias de este lote."""
        return max(self.estimado(), self.facturado)

    def horas(self):
        return (time.time() - self.t0) / 3600


# ---------------------------------------------------------------- una máquina
class Maquina(threading.Thread):
    def __init__(self, oferta, orq, n):
        super().__init__(daemon=True)
        self.o, self.orq, self.n = oferta, orq, n
        self.id = None
        self.dest = None
        self.dph = oferta["_dph"]
        # deja de tomar trabajos y acaba lo que tiene
        self.terminar = threading.Event()
        self.ya = threading.Event()  # destruir ya
        self.vivo = True
        self.lista = False
        self.fallo = None
        self.en_curso = {}  # fuente -> trabajo
        self.lock = threading.Lock()
        self.audio_s = 0.0
        self.hechos = 0
        self.t_lista = None
        self.ultimo_trabajo = time.time()
        self.errores_seguidos = 0
        self.nombre = f"m{n}"
        # controles: la máquina no publica nada hasta que pase su primera
        # comprobación
        self.aprobada = False
        self.condenada = False
        self.retenidas = []
        self.n_validas = 0
        self.invalidas = 0
        self.elegidos = {}
        self.forzar_muestra = False
        # tras una comprobación fallida: {"canales", "faltan", "pend",
        # "ok", "fallos", "saltadas", "origen"}
        self.duda = None

    # -- ssh/scp con conexión compartida
    def _ssh_base(self):
        return VL.opciones_ssh(self.id) + [
            "-o",
            "ControlMaster=auto",
            "-o",
            f"ControlPath={os.path.expanduser('~/.ssh/vr-%C')}",
            "-o",
            "ControlPersist=120",
        ]

    def ssh(self, orden, tiempo=3600):
        h, p = self.dest
        return subprocess.run(
            ["ssh", "-p", p] + self._ssh_base() + [f"root@{h}", orden],
            capture_output=True,
            text=True,
            timeout=tiempo,
            env=VL.sin_clave(),
        )

    def scp(self, origen, destino, subir=True, carpeta=False, tiempo=1800):
        h, p = self.dest
        a = (
            ["scp", "-q", "-P", p]
            + self._ssh_base()
            + (["-r"] if carpeta else [])
        )
        a += (
            [origen, f"root@{h}:{destino}"]
            if subir
            else [f"root@{h}:{origen}", destino]
        )
        subprocess.run(
            a,
            check=True,
            timeout=tiempo,
            capture_output=True,
            env=VL.sin_clave(),
        )

    def log(self, *a):
        log(f"[{self.nombre} {self.id or '-'}]", *a)

    # -- ciclo de vida
    def run(self):
        try:
            self.crear()
            self.preparar()
            self.lista = True
            self.t_lista = time.time()
            self.ultimo_trabajo = time.time()
            ranuras = [
                threading.Thread(target=self.ranura, args=(k,), daemon=True)
                for k in range(self.orq.a.ranuras)
            ]
            for r in ranuras:
                r.start()
            for r in ranuras:
                while r.is_alive():
                    r.join(10)
                    if self.ya.is_set():
                        break
                if self.ya.is_set():
                    break
            if self.fallo:
                raise RuntimeError(self.fallo)
        except Exception as e:
            self.fallo = str(e)[:600]
            self.log("FALLO:", self.fallo)
        finally:
            self.ya.set()
            with self.lock:
                quedan = list(self.en_curso.values())
                self.en_curso.clear()
            for t in quedan:
                devolver(t)
            self.destruir()
            self.vivo = False

    def crear(self):
        o = self.o
        r = api(
            "PUT",
            f"/v0/asks/{o['id']}/",
            {
                "image": IMAGEN,
                "disk": DISCO,
                "runtype": "ssh_direct",
                "label": ETIQUETA,
                "target_state": "running",
                "cancel_unavail": True,
            },
        )
        self.id = r.get("new_contract")
        if not self.id:
            raise RuntimeError(f"no se creó la instancia: {r}")
        self.t0 = time.time()
        tope_usd = round(
            min(
                self.orq.a.tope_usd,
                self.dph * 1.6 * (self.orq.a.tope_horas + 0.5),
            ),
            3,
        )
        apuntar(
            self.id,
            self.dph,
            tope_usd,
            self.orq.a.tope_horas + 0.5,
            "creada",
            f"{o.get('gpu_name')} · {ETIQUETA}",
        )
        self.orq.gasto.alta(
            self.id,
            self.dph,
            o.get("inet_down_cost") or 0,
            o.get("inet_up_cost") or 0,
        )
        tocar(self.id)
        self.log(f"creada · {describir(o)}")

    def preparar(self):
        while True:  # arranque y SSH
            if self.ya.is_set():
                raise RuntimeError("parada durante el arranque")
            x = next((y for y in instancias() if y.get("id") == self.id), None)
            if x and x.get("dph_total"):
                self.dph = max(self.dph, x["dph_total"])
                self.orq.gasto.precio(self.id, self.dph)
            if x and x.get("actual_status") == "running" and VL.ssh_destino(x):
                self.dest = VL.ssh_destino(x)
                try:
                    if self.ssh("true", 60).returncode == 0:
                        break
                except subprocess.TimeoutExpired:
                    pass
            if time.time() - self.t0 > 900:
                raise RuntimeError("no arrancó en 15 min")
            tocar(self.id)
            time.sleep(15)
        self.log(
            f"arrancada en {(time.time() - self.t0) / 60:.1f} min · "
            f"{self.dph:.4f} $/h real · instalando"
        )
        # un corte de red o de pip a mitad: se repite una vez (lo ya
        # instalado se salta)
        for intento in (1, 2):
            s = self.ssh(VL.INSTALAR + "\nmkdir -p /w/data /w/procesos\n", 1800)
            tocar(self.id)
            if not s.returncode:
                break
            self.log(
                f"instalación, intento {intento}: código {s.returncode} · "
                f"{(s.stderr.strip() or s.stdout.strip())[-300:]!r}"
            )
            if intento == 2:
                raise RuntimeError(
                    f"instalación: código {s.returncode} · "
                    + (s.stderr.strip() or s.stdout.strip())[-500:]
                )
            time.sleep(20)
        self.log((s.stdout.strip().splitlines() or [""])[-1])
        # autodestrucción por si este ordenador se cae: tope de horas del lote +
        # 30 min desde el arranque del orquestador
        resto = (self.orq.a.tope_horas + 0.5) * 3600 - (
            time.time() - self.orq.gasto.t0
        )
        s = self.ssh(orden_autodestruccion(max(600, resto)), 60)
        self.log(
            f"autodestrucción armada en {max(600, resto) / 3600:.1f} h: "
            f"{s.stdout.strip() or s.stderr.strip()[-100:]}"
        )
        for f in ("transcribir.py", "diarizar.py", "asr_servidor.py"):
            self.scp(
                os.path.join(RAIZ, "procesos", "20_transcribir", f), "/w/py/"
            )
        self.scp(
            VL.MODELO_PYANNOTE, "/root/.cache/huggingface/hub/", carpeta=True
        )
        # el mismo servidor ASR que en local: un proceso por carril, el modelo
        # cargado una vez
        s = self.ssh(
            VL.ENTORNO
            + "export CUDA_VISIBLE_DEVICES=0; for C in whisper voces; do "
            "setsid nohup /opt/t/bin/python -I py/asr_servidor.py 0 $C > "
            "/w/asr.$C.log 2>&1 < /dev/null & done; "
            "for k in $(seq 90); do [ -S data/.asr_gpu0.whisper.sock ] && [ "
            "-S data/.asr_gpu0.voces.sock ] && echo OK && exit 0; sleep "
            "2; done; "
            "tail -c 600 /w/asr.whisper.log /w/asr.voces.log; exit 1",
            300,
        )
        if s.returncode:
            raise RuntimeError("servidor ASR: " + (s.stdout + s.stderr)[-600:])
        tocar(self.id)
        self.log(
            f"lista en {(time.time() - self.t0) / 60:.1f} min · servidores "
            "whisper y voces arriba"
        )

    def ranura(self, k):
        while not self.ya.is_set():
            if self.terminar.is_set() or not self.orq.aceptando:
                return
            t = tomar()
            if t is None:
                if (
                    time.time() - self.ultimo_trabajo
                    > self.orq.a.ociosa_min * 60
                    and not self.en_curso
                ):
                    self.log(
                        f"sin trabajo {self.orq.a.ociosa_min} min: se cierra"
                    )
                    self.terminar.set()
                    return
                time.sleep(10)
                continue
            with self.lock:
                self.en_curso[t["fuente"]] = t
            self.ultimo_trabajo = time.time()
            ok = False
            for intento in (1, 2):
                if self.ya.is_set():
                    break
                try:
                    self.procesar(t, k)
                    ok = True
                    self.errores_seguidos = 0
                    break
                except FalloTrabajo as e:
                    self.log(
                        f"{t['fuente']}: fallo del trabajo (intento "
                        f"{intento}): {e}"
                    )
                except Exception as e:
                    self.errores_seguidos += 1
                    self.log(
                        f"{t['fuente']}: error de la máquina (intento "
                        f"{intento}, {self.errores_seguidos} seguidos): "
                        f"{str(e)[:300]}"
                    )
                    if self.errores_seguidos >= 3:
                        self.fallo = f"3 errores seguidos: {str(e)[:300]}"
                        self.ya.set()
                        break
                    time.sleep(20)
            with self.lock:
                quitado = self.en_curso.pop(t["fuente"], None)
            if ok:
                continue
            if self.ya.is_set() and quitado:
                devolver(t)  # la máquina se cae: otra lo hará
            elif quitado:
                if os.path.exists(t["_ruta"]):
                    # falla dos veces el mismo audio: R lo
                    # anota y suelta la reserva
                    escribir_fin(t, 1, 0)
                    os.unlink(t["_ruta"])
                self.log(
                    f"{t['fuente']}: FALLIDO (se devuelve a R con código 1)"
                )
            self.ultimo_trabajo = time.time()

    def procesar(self, t, k):
        tocar(self.id)
        t1 = time.time()
        b = t["fuente"]
        nom = f"{b}__{os.path.basename(t['audio'])}"
        q = shlex.quote
        mb = os.path.getsize(t["audio"]) / 1e6
        self.scp(t["audio"], f"/w/audio/{nom}", tiempo=1800)
        t_sub = time.time() - t1
        s = self.ssh(
            VL.ENTORNO + "export CUDA_VISIBLE_DEVICES=0; /opt/t/bin/python -I "
            f"py/transcribir.py {q('audio/' + nom)} "
            f"{q('sal/' + b + '.json')} "
            "--modelo large-v3-turbo --idioma es > "
            f"{q('sal/' + b + '.log')} 2>&1 && "
            f"/opt/t/bin/python -I py/diarizar.py {q('audio/' + nom)} "
            f"{q('sal/' + b + '.json')} "
            f"{q('sal/' + b + '.voces.json')} "
            f">> {q('sal/' + b + '.log')} 2>&1; echo $?",
            4 * 3600,
        )
        limpiar = (
            f"rm -f {q('/w/audio/' + nom)} "
            f"{q('/w/sal/' + b + '.json')} "
            f"{q('/w/sal/' + b + '.voces.json')} "
            f"{q('/w/sal/' + b + '.log')}"
        )
        if s.stdout.strip().splitlines()[-1:] != ["0"]:
            if s.returncode == 255:
                raise RuntimeError(f"ssh: {s.stderr[-300:]}")
            cola_log = self.ssh(
                f"tail -c 800 {q('/w/sal/' + b + '.log')}; {limpiar}", 60
            ).stdout
            raise FalloTrabajo(cola_log.replace("\n", " | ")[-500:])
        # R lo abandonó mientras: no se trae nada
        if not os.path.exists(t["_ruta"]):
            self.ssh(limpiar, 60)
            self.log(f"{b}: abandonado por R, se descarta")
            return
        # recepción aislada: los dos ficheros por nombre a salidas/<fuente>/,
        # nunca carpetas
        d = os.path.join(SALIDAS, b)
        shutil.rmtree(d, ignore_errors=True)
        os.makedirs(d)
        rx = {
            "sal": os.path.join(d, "transcripcion.json"),
            "voces": os.path.join(d, "voces.json"),
        }
        self.scp(f"/w/sal/{b}.json", rx["sal"], subir=False, tiempo=600)
        self.scp(f"/w/sal/{b}.voces.json", rx["voces"], subir=False, tiempo=600)
        self.ssh(limpiar, 60)
        seg = time.time() - t1
        motivo = VV.validar(rx["sal"], rx["voces"], t["audio"])
        try:
            dur = (
                float(
                    json.load(open(rx["voces"], encoding="utf-8")).get(
                        "duracion_s"
                    )
                    or 0
                )
                if not motivo
                else 0.0
            )
        except Exception:
            dur = 0.0
        self.orq.gasto.trafico(self.id, mb + 2)
        self.audio_s += dur
        self.hechos += 1
        self.ultimo_trabajo = time.time()
        vel = self.audio_s / max(1, time.time() - self.t_lista)
        self.log(
            f"r{k} {b}: {dur / 60:.0f} min de audio en {seg:.0f} s (subida "
            f"{t_sub:.0f} s) · {self.hechos} hechos · "
            f"{vel:.1f} h/h desde que está lista · "
            f"{self.orq.gasto.gastado():.3f} $ en total"
            + (f" · NO VÁLIDA: {motivo}" if motivo else "")
        )
        pieza = {
            "t": t,
            "dir": d,
            "rx": rx,
            "seg": seg,
            "subida": t_sub,
            "audio_s": dur,
            "maquina": self,
            "recibido": datetime.datetime.now().isoformat(timespec="seconds"),
        }
        self.orq.recibir(self, pieza, motivo)
        tocar(self.id)

    def destruir(self):
        if not self.id:
            return
        sigue = True
        for intento in range(4):
            try:
                api("DELETE", f"/v0/instances/{self.id}/")
                for _ in range(12):
                    time.sleep(5)
                    if not any(y.get("id") == self.id for y in instancias()):
                        sigue = False
                        break
                if not sigue:
                    break
            except Exception as e:
                self.log(f"error al destruir (intento {intento + 1}): {e}")
                time.sleep(10)
        self.orq.gasto.baja(self.id)
        horas = (time.time() - self.t0) / 3600
        apuntar(
            self.id,
            self.dph,
            "",
            "",
            "SIGUE ENCENDIDA" if sigue else "destruida",
            f"{self.hechos} fuentes · {self.audio_s / 3600:.1f} h de audio "
            f"· {horas:.2f} h · ~{self.dph * horas:.3f} $"
            + (f" · fallo: {self.fallo[:120]}" if self.fallo else ""),
        )
        try:
            os.unlink(os.path.join(LATIDOS_MAQ, str(self.id)))
        except OSError:
            pass
        self.log(
            (
                "¡ATENCIÓN! sigue encendida: destrúyela en la web · "
                if sigue
                else "destruida · "
            )
            + f"{self.hechos} fuentes, {self.audio_s / 3600:.1f} h de audio "
            f"en {horas:.2f} h"
        )


class FalloTrabajo(Exception):
    pass


# ---------------------------------------------------------------- orquestador
class Orquestador:
    def __init__(self, a):
        self.a = a
        self.aceptando = True
        self.maquinas = []
        self.fallos = 0
        self.usadas = set()  # ofertas ya intentadas
        self.malas = set()  # máquinas físicas que fallaron
        self.gasto = Gasto(a.tope_usd, a.tope_horas)
        self.sin_pendientes_desde = time.time()
        self.motivo = ""
        self.ctrl_lock = threading.RLock()
        self.cola_ctrl = queue.Queue()
        self.pendientes_ctrl = 0
        self.parar_ctrl = threading.Event()
        self.hilo_ctrl = threading.Thread(target=self.comprobador, daemon=True)
        self.hilo_ctrl.start()

    # ------------------------------------------------ controles de lo recibido
    def muestra(self, m, p=None):
        """¿Se comprueba en local esta pieza válida de la máquina? La
        primera siempre; luego una al azar de cada 20. Con la máquina en
        duda (una comprobación falló), las siguientes piezas de OTRO
        tipo de audio (otro canal) hasta completar EXTRA; si tras 6
        piezas seguidas del mismo canal no hay otra, vale cualquiera."""
        if m.duda is not None:
            d = m.duda
            if d["faltan"] <= 0:
                return False
            c = canal(p) if p else ""
            if c not in d["canales"] or d["saltadas"] >= 6:
                d["faltan"] -= 1
                d["pend"] += 1
                d["canales"].add(c)
                d["saltadas"] = 0
                p["extra"] = True
                return True
            d["saltadas"] += 1
            return False
        k = m.n_validas
        m.n_validas += 1
        if k == 0 or m.forzar_muestra:
            m.forzar_muestra = False
            return True
        bloque = (k - 1) // CADA
        if bloque not in m.elegidos:
            m.elegidos[bloque] = random.randrange(CADA)
        return (k - 1) % CADA == m.elegidos[bloque]

    def recibir(self, m, p, motivo):
        t = p["t"]
        if motivo:
            VV.anotar(
                t["fuente"],
                m.id,
                m.o.get("gpu_name"),
                "validacion",
                "falla",
                motivo,
            )
            self.descartar(p, 2, f"no válida: {motivo}")
            m.invalidas += 1
            if m.invalidas >= 2 and not m.condenada:
                m.fallo = "dos piezas no válidas"
                m.ya.set()
            return
        VV.anotar(t["fuente"], m.id, m.o.get("gpu_name"), "validacion", "ok")
        with self.ctrl_lock:
            if m.condenada:
                self.descartar(p, 3, "máquina condenada")
                return
            if self.muestra(m, p):
                p["muestra"] = True
                self.pendientes_ctrl += 1
                self.cola_ctrl.put(p)
            elif not m.aprobada or m.duda is not None:
                m.retenidas.append(p)
            else:
                self.publicar(p)

    def publicar(self, p, parecido=None):
        """Pasa la pieza validada a su sitio definitivo, con su
        procedencia, y avisa a R («.fin» 0)."""
        t, m, rx = p["t"], p["maquina"], p["rx"]
        if not os.path.exists(t["_ruta"]):
            # R la abandonó
            shutil.rmtree(p["dir"], ignore_errors=True)
            return
        os.replace(rx["sal"], t["sal"])
        os.replace(rx["voces"], t["voces"])
        h = hashlib.sha256(open(t["voces"], "rb").read()).hexdigest()
        # procedencia (aparte: el JSON queda igual que el local)
        with open(t["voces"] + ".vast.json", "w") as f:
            json.dump(
                {
                    "fuente": t["fuente"],
                    "instancia": m.id,
                    "gpu": m.o.get("gpu_name"),
                    "dph": m.dph,
                    "segundos": round(p["seg"]),
                    "subida_s": round(p["subida"]),
                    "audio_s": p["audio_s"],
                    "fin": p["recibido"],
                    "validacion": "ok",
                    "muestra": bool(p.get("muestra")),
                    "parecido_local": parecido,
                    "maquina_aprobada": m.aprobada,
                    "sha256_voces": h,
                    "autor": "asistente:claude",
                },
                f,
            )
        escribir_fin(t, 0, p["seg"])
        try:
            os.unlink(t["_ruta"])
        except OSError:
            pass
        shutil.rmtree(p["dir"], ignore_errors=True)

    def descartar(self, p, codigo, motivo):
        t = p["t"]
        # lo descartado se guarda aparte (nunca se carga; se puede recuperar):
        # por comprobación o condena, en condenadas/<instancia>/<fuente>-<t>/;
        # por validación, en salidas/_descartadas/
        try:
            base = (
                os.path.join(CONDENADAS, str(p["maquina"].id))
                if codigo == 3
                else os.path.join(SALIDAS, "_descartadas")
            )
            dst = os.path.join(
                base, f"{t['fuente']}-{p['maquina'].id}-{int(time.time())}"
            )
            os.makedirs(os.path.dirname(dst), exist_ok=True)
            os.replace(p["dir"], dst)
            with open(os.path.join(dst, "motivo.txt"), "w") as f:
                f.write(
                    f"{datetime.datetime.now().isoformat(timespec='seconds')} "
                    f"código {codigo}: {motivo}\n"
                )
            with open(os.path.join(dst, "meta.json"), "w") as f:
                json.dump(
                    {
                        "fuente": t["fuente"],
                        "audio": t["audio"],
                        "sal": t["sal"],
                        "voces": t["voces"],
                        "instancia": p["maquina"].id,
                        "gpu": p["maquina"].o.get("gpu_name"),
                        "canal": canal(p),
                        "codigo": codigo,
                        "motivo": motivo,
                        "recibido": p.get("recibido"),
                        "seg": p.get("seg"),
                        "audio_s": p.get("audio_s"),
                        "autor": "asistente:claude",
                    },
                    f,
                    ensure_ascii=False,
                )
        except OSError:
            shutil.rmtree(p["dir"], ignore_errors=True)
        if os.path.exists(t["_ruta"]):
            escribir_fin(t, codigo, 0)
            try:
                os.unlink(t["_ruta"])
            except OSError:
                pass
        log(
            f"[{p['maquina'].nombre} {p['maquina'].id}] {t['fuente']}: "
            f"DESCARTADA (código {codigo}): {motivo}"
        )

    def condenar(self, m, motivo):
        with self.ctrl_lock:
            if m.condenada:
                return
            m.condenada = True
            m.fallo = f"comprobación: {motivo}"
            m.ya.set()
            if m.o.get("machine_id"):
                # el host entero, ya (antes de dar de alta otra máquina)
                self.malas.add(m.o["machine_id"])
            d = os.path.join(CONDENADAS, str(m.id))
            os.makedirs(d, exist_ok=True)
            # esta marca (no la carpeta) es la que mira R
            with open(os.path.join(d, "CONDENADA"), "w") as f:
                f.write(
                    f"{datetime.datetime.now().isoformat(timespec='seconds')} "
                    f"{motivo}\n"
                )
            ret, m.retenidas = m.retenidas, []
        for r in ret:
            self.descartar(r, 3, "máquina condenada")
        log(
            f"[{m.nombre} {m.id}] CONDENADA ({motivo}): se destruye y se "
            "revierte lo ya cargado"
        )
        subprocess.Popen(
            [
                "/usr/bin/Rscript",
                os.path.join(
                    RAIZ, "procesos", "20_transcribir", "vast_control.R"
                ),
                "revertir",
                str(m.id),
            ],
            cwd=RAIZ,
            env=VL.sin_clave(),
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            start_new_session=True,
        )

    def comprobador(self):
        """Repite en local las piezas elegidas (una a la vez) y aprueba
        o condena su máquina."""
        while not (self.parar_ctrl.is_set() and self.cola_ctrl.empty()):
            try:
                p = self.cola_ctrl.get(timeout=5)
            except queue.Empty:
                continue
            m, t = p["maquina"], p["t"]
            try:
                if m.condenada:
                    self.descartar(p, 3, "máquina condenada")
                    continue
                det = {}
                try:
                    ok, pc = VV.comprobar(
                        t["audio"], p["rx"]["sal"], t["fuente"], det
                    )
                # fallo local (no de la máquina): la pieza no
                # se carga y se elige otra
                except Exception as e:
                    VV.anotar(
                        t["fuente"],
                        m.id,
                        m.o.get("gpu_name"),
                        "muestra",
                        "no_comprobada",
                        str(e),
                    )
                    self.descartar(p, 3, f"no se pudo comprobar en local: {e}")
                    with self.ctrl_lock:
                        if not m.aprobada:
                            m.forzar_muestra = True
                    continue
                VV.anotar(
                    t["fuente"],
                    m.id,
                    m.o.get("gpu_name"),
                    "muestra",
                    "ok" if ok else "falla",
                    json.dumps(det) if det else "",
                    pc,
                )
                log(
                    f"[{m.nombre} {m.id}] comprobación de {t['fuente']}: "
                    f"{pc} % → {'pasa' if ok else 'FALLA'}"
                    + (f" · {det}" if det else "")
                )
                p["parecido"] = pc
                if p.get("extra"):
                    self.resolver_duda(m, p, ok, pc)
                    continue
                if not ok:
                    # un fallo no condena: la pieza se aparta (no se carga) y se
                    # comprueban EXTRA más de otro tipo de audio
                    self.descartar(
                        p,
                        3,
                        f"comprobación {pc} % (aislada hasta ver {EXTRA} más)",
                    )
                    with self.ctrl_lock:
                        m.duda = {
                            "canales": {canal(p)},
                            "faltan": EXTRA,
                            "pend": 0,
                            "ok": 0,
                            "fallos": 0,
                            "saltadas": 0,
                            "origen": t["fuente"],
                            "parecido": pc,
                            "retenidas_ok": [],
                        }
                    log(
                        f"[{m.nombre} {m.id}] EN DUDA por {t['fuente']} "
                        f"({pc} %): se comprueban {EXTRA} piezas más de "
                        "otro tipo"
                    )
                    continue
                with self.ctrl_lock:
                    primera = not m.aprobada
                    m.aprobada = True
                    self.publicar(p, pc)
                    ret, m.retenidas = m.retenidas, []
                    for r in ret:
                        self.publicar(r)
                if primera:
                    log(
                        f"[{m.nombre} {m.id}] aprobada: se publican "
                        f"{len(ret)} piezas retenidas"
                    )
            except Exception as e:
                log("comprobador: error:", e)
            finally:
                with self.ctrl_lock:
                    self.pendientes_ctrl -= 1

    def resolver_duda(self, m, p, ok, pc):
        """Resultado de una comprobación de más con la máquina en duda.
        Con las EXTRA hechas: mayoría de fallos → condena (revierte todo
        y lo guarda en condenadas/<instancia>/); si no, el fallo era
        aislado y se sigue."""
        t = p["t"]
        with self.ctrl_lock:
            d = m.duda
            # ya resuelta (p. ej., condenada): se trata como una pieza normal
            if d is None:
                if ok and not m.condenada:
                    self.publicar(p, pc)
                else:
                    self.descartar(
                        p,
                        3,
                        f"comprobación {pc} %"
                        if not ok
                        else "máquina condenada",
                    )
                return
            d["pend"] -= 1
            if ok:
                d["ok"] += 1
                d["retenidas_ok"].append(p)
            else:
                d["fallos"] += 1
                self.descartar(p, 3, f"comprobación de más {pc} %")
            hechas = d["ok"] + d["fallos"]
            log(
                f"[{m.nombre} {m.id}] en duda · comprobación de más "
                f"{t['fuente']} ({canal(p)}): {pc} % → "
                f"{'pasa' if ok else 'FALLA'} · {d['fallos']} fallos de "
                f"{hechas} (de {EXTRA})"
            )
            decidir = (
                d["fallos"] * 2 > EXTRA
                or d["ok"] * 2 > EXTRA
                or (d["faltan"] <= 0 and d["pend"] <= 0)
            )
            if not decidir:
                return
            m.duda = None
            if d["fallos"] * 2 > EXTRA:
                motivo = (
                    f"{d['origen']} {d['parecido']} % y {d['fallos']} "
                    f"de {hechas} comprobaciones de más < {VV.UMBRAL} %"
                )
                for r in d["retenidas_ok"]:
                    self.descartar(r, 3, "máquina condenada")
                self.condenar(m, motivo)
                return
            m.aprobada = True
            ret, m.retenidas = d["retenidas_ok"] + m.retenidas, []
            for r in ret:
                self.publicar(r, r.get("parecido"))
            # lo que llegó mientras y estaba elegido como «de más» pero sin
            # comprobar sigue en la cola: se publicará al pasar
        log(
            f"[{m.nombre} {m.id}] fallo AISLADO ({d['origen']} "
            f"{d['parecido']} %; {d['ok']} de {hechas} de más pasan): "
            f"solo se aparta esa pieza; se publican {len(ret)} retenidas"
        )

    def duda_huerfana(self):
        """Máquina muerta con la duda sin resolver y nada en cola: no
        llegarán más piezas suyas. Lo retenido se aparta
        (condenadas/<instancia>/, vuelve a la lista) y lo ya cargado se
        deja: no hay pruebas para revertirlo."""
        with self.ctrl_lock:
            for m in self.maquinas:
                d = m.duda
                if d is None or m.vivo or d["pend"] > 0:
                    continue
                m.duda = None
                ret = d["retenidas_ok"] + m.retenidas
                m.retenidas = []
                for r in ret:
                    self.descartar(
                        r,
                        3,
                        "máquina en duda que se cerró sin completar las "
                        "comprobaciones",
                    )
                log(
                    f"[{m.nombre} {m.id}] duda sin resolver al cerrarse: "
                    f"{len(ret)} retenidas apartadas; lo cargado se "
                    "deja"
                )

    def ctrl_ocupado(self):
        self.duda_huerfana()
        with self.ctrl_lock:
            return self.pendientes_ctrl > 0 or any(
                m.retenidas for m in self.maquinas
            )

    def latido(self):
        vivas = [m for m in self.maquinas if m.vivo]
        d = {
            "t": time.time(),
            "pid": os.getpid(),
            "aceptando": self.aceptando,
            "motivo": self.motivo,
            "maquinas": [
                {
                    "id": m.id,
                    "gpu": m.o.get("gpu_name"),
                    "dph": round(m.dph, 4),
                    "lista": m.lista,
                    "en_curso": len(m.en_curso),
                    "hechos": m.hechos,
                    "aprobada": m.aprobada,
                    "retenidas": len(m.retenidas),
                    "audio_h": round(m.audio_s / 3600, 2),
                    "h_por_h": round(
                        m.audio_s / max(1, time.time() - m.t_lista), 1
                    )
                    if m.t_lista
                    else None,
                }
                for m in vivas
            ],
            "gastado": round(self.gasto.gastado(), 4),
            "estimado": round(self.gasto.estimado(), 4),
            "bajada_credito": round(
                self.gasto.credito0 - self.gasto.credito, 4
            ),
            "credito": self.gasto.credito,
            "facturado": round(self.gasto.facturado, 4),
            "credito0": self.gasto.credito0,
            "tope_usd": self.a.tope_usd,
            "tope_horas": self.a.tope_horas,
            "horas": round(self.gasto.horas(), 3),
            "pendientes": len(pendientes()),
            "en_curso": len(glob.glob(os.path.join(EN_CURSO, "fue_*.json"))),
            "controles_pendientes": self.pendientes_ctrl,
            "retenidas": sum(len(m.retenidas) for m in self.maquinas),
            "en_duda": [
                m.id for m in self.maquinas if m.duda is not None and m.vivo
            ],
            "aprobadas": [m.id for m in self.maquinas if m.aprobada],
            "condenadas": [m.id for m in self.maquinas if m.condenada],
        }
        tmp = LATIDO + ".tmp"
        with open(tmp, "w") as f:
            json.dump(d, f)
        os.replace(tmp, LATIDO)

    def nueva_maquina(self):
        try:
            os_ = [
                o
                for o in ofertas(self.a.max_dph, self.a.min_ram)
                if o["id"] not in self.usadas
                and o.get("machine_id") not in self.malas
            ]
        except Exception as e:
            log("ofertas: no se pudieron buscar:", e)
            return
        if self.a.gpu:
            os_ = [o for o in os_ if o.get("gpu_name") in self.a.gpu]
        if not os_:
            log("sin ofertas que cumplan los mínimos")
            return
        o = os_[0]
        self.usadas.add(o["id"])
        m = Maquina(o, self, len(self.maquinas) + 1)
        self.maquinas.append(m)
        m.start()

    def destruir_todo(self, motivo):
        log("DESTRUIR TODO:", motivo)
        for m in self.maquinas:
            m.ya.set()

    def bucle(self):
        ultimo_alta = 0
        ultimo_credito = 0
        while True:
            ahora = time.time()
            if ahora - ultimo_credito > 60:
                self.gasto.actualizar_credito()
                ultimo_credito = ahora
                # $/h real de cada instancia (con disco)
                for x in instancias():
                    if x.get("label") == ETIQUETA:
                        self.gasto.precio(x.get("id"), x.get("dph_total"))
            g = self.gasto.gastado()
            h = self.gasto.horas()
            vivas = [m for m in self.maquinas if m.vivo]
            # para acabar lo en curso (~10 min por máquina) hace falta margen
            margen = self.gasto.por_hora() * 0.2 + 0.05
            if os.path.exists(PARAR_YA):
                self.aceptando = False
                self.motivo = "PARAR_VAST_YA"
                self.destruir_todo("PARAR_VAST_YA")
            elif g >= self.a.tope_usd or h >= self.a.tope_horas + 0.25:
                self.aceptando = False
                self.motivo = f"tope pasado ({g:.3f} $, {h:.2f} h)"
                self.destruir_todo(self.motivo)
            elif self.aceptando and (
                os.path.exists(PARAR)
                or g + margen >= self.a.tope_usd
                or h >= self.a.tope_horas
                or self.gasto.credito < self.a.piso_credito
            ):
                self.aceptando = False
                self.motivo = (
                    "PARAR_VAST"
                    if os.path.exists(PARAR)
                    else f"crédito de la cuenta {self.gasto.credito:.2f} $ "
                    f"< {self.a.piso_credito} $"
                    if self.gasto.credito < self.a.piso_credito
                    else f"cerca del tope ({g:.3f} $ + {margen:.3f}, {h:.2f} h)"
                )
                log("deja de aceptar trabajos:", self.motivo)
                for m in vivas:
                    m.terminar.set()
            n_pend = len(pendientes())
            if n_pend:
                self.sin_pendientes_desde = ahora
            # altas: una cada 20 s, si hay trabajo y queda presupuesto para
            # preparar otra (~0,1 $ con margen)
            if (
                self.aceptando
                and n_pend
                and len(vivas) < self.a.maquinas
                and self.fallos < 2 * self.a.maquinas
                and ahora - ultimo_alta > 20
                and g + margen + 0.1 < self.a.tope_usd
                and h < self.a.tope_horas - 0.5
            ):
                self.nueva_maquina()
                ultimo_alta = ahora
            for m in self.maquinas:
                if not m.vivo and not getattr(m, "_contado", False):
                    m._contado = True
                    if m.fallo:
                        self.fallos += 1
                        if m.o.get("machine_id"):
                            self.malas.add(m.o["machine_id"])
            # latido por máquina (lo mira el vigilante): mientras
            # se prepara o tiene trabajos
            for m in self.maquinas:
                if m.vivo and m.id and (not m.lista or m.en_curso):
                    tocar(m.id)
            self.latido()
            vivas = [m for m in self.maquinas if m.vivo]
            if (
                not vivas
                and not self.ctrl_ocupado()
                and (
                    not self.aceptando
                    or (
                        ahora - self.sin_pendientes_desde
                        > self.a.espera_min * 60
                        and not glob.glob(os.path.join(EN_CURSO, "fue_*.json"))
                    )
                )
            ):
                log(
                    "fin:",
                    self.motivo
                    or f"sin trabajos pendientes en {self.a.espera_min} min",
                )
                break
            if self.fallos >= 2 * self.a.maquinas and not vivas:
                log("demasiadas máquinas fallidas: fin")
                break
            time.sleep(15)


def vigilante_en_marcha():
    p = os.path.join(DIR_VAST, "vigilante.pid")
    try:
        pid = int(open(p).read().strip())
        return os.path.exists(f"/proc/{pid}")
    except Exception:
        return False


def arrancar_vigilante(a):
    if vigilante_en_marcha():
        log("vigilante ya en marcha")
        return
    subprocess.Popen(
        [
            sys.executable,
            "-I",
            os.path.join(
                RAIZ, "procesos", "20_transcribir", "vast_vigilante.py"
            ),
            "--bucle",
            "--fondo",
            "--ociosa-min",
            str(a.vigilante_min),
        ],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        start_new_session=True,
        cwd=RAIZ,
        env=os.environ.copy(),
    )
    log("vigilante arrancado (data/vast/vigilante.log)")


def a_fondo(registro):
    """Se separa del lanzador: el padre sale y el hijo sigue. Su salida pasa
    por un proceso filtro que tapa la clave (como el lanzador) antes de
    llegar al registro."""
    if os.fork():
        print(
            f"en segundo plano · registro {os.path.relpath(registro, RAIZ)}",
            flush=True,
        )
        os._exit(0)
    os.setsid()
    if os.fork():
        os._exit(0)
    r, w = os.pipe()
    # filtro: lee la salida y la escribe en el registro con la clave tapada
    if os.fork() == 0:
        os.close(w)
        # suelta la tubería del lanzador (si no, el lanzador no acaba)
        nul = os.open(os.devnull, os.O_RDWR)
        os.dup2(nul, 0)
        os.dup2(nul, 1)
        os.dup2(nul, 2)
        k = os.environ.pop("VAST_AI_API_KEY", "")
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
        signal.signal(signal.SIGHUP, signal.SIG_IGN)
        with (
            os.fdopen(r, "r", errors="replace") as ent,
            open(registro, "a", buffering=1) as sal,
        ):
            for linea in ent:
                sal.write(linea.replace(k, "[CLAVE]") if k else linea)
        os._exit(0)
    os.close(r)
    nul = os.open(os.devnull, os.O_RDONLY)
    os.dup2(nul, 0)
    os.dup2(w, 1)
    os.dup2(w, 2)
    os.close(w)
    sys.stdout = os.fdopen(1, "w", buffering=1)
    sys.stderr = os.fdopen(2, "w", buffering=1)


def main():
    ap = argparse.ArgumentParser(allow_abbrev=False)
    ap.add_argument("--buscar", action="store_true")
    ap.add_argument("--maquinas", type=int, default=4)
    ap.add_argument(
        "--ranuras",
        type=int,
        default=3,
        help="trabajos a la vez por máquina (subida, Whisper, voces)",
    )
    ap.add_argument("--tope-usd", type=float)
    ap.add_argument("--tope-horas", type=float)
    ap.add_argument("--max-dph", type=float, default=0.25)
    ap.add_argument("--min-ram", type=int, default=16)
    ap.add_argument(
        "--gpu",
        nargs="*",
        help="limitar a estos modelos de GPU (p. ej. 'RTX A4000' 'RTX 3090')",
    )
    ap.add_argument(
        "--ociosa-min",
        type=float,
        default=8,
        help="una máquina sin trabajo tanto tiempo se cierra",
    )
    ap.add_argument(
        "--espera-min",
        type=float,
        default=20,
        help="sin máquinas ni trabajos tanto tiempo: fin",
    )
    ap.add_argument("--vigilante-min", type=float, default=20)
    ap.add_argument(
        "--piso-credito",
        type=float,
        default=1.5,
        help="con el crédito de la cuenta por debajo, deja de aceptar",
    )
    ap.add_argument("--fondo", action="store_true")
    a = ap.parse_args()

    if a.buscar:
        os_ = ofertas(a.max_dph, a.min_ram)
        for o in os_[:25]:
            log(describir(o))
        log(
            f"{len(os_)} ofertas con GPU conocida por debajo de {a.max_dph} $/h"
        )
        return
    # mismos máximos que procesos/20_transcribir/vast_lanzar.sh, por si se llama
    # sin él (2026-11-25)
    if (
        (a.tope_usd or 0) > 8
        or (a.tope_horas or 0) > 12
        or not 1 <= a.maquinas <= 4
    ):
        sys.exit("tope fuera de los máximos (8 $, 12 h, 4 máquinas)")
    if a.tope_usd is None or a.tope_horas is None:
        sys.exit("Faltan --tope-usd y --tope-horas.")
    if not os.path.isdir(VL.MODELO_PYANNOTE):
        sys.exit(f"Falta el modelo de pyannote en {VL.MODELO_PYANNOTE}")
    for d in (COLA, EN_CURSO, LATIDOS_MAQ, KNOWN):
        os.makedirs(d, exist_ok=True)
    cerrojo = os.path.join(DIR_VAST, ".rehacer.lock")
    if a.fondo:
        a_fondo(os.path.join(DIR_VAST, "rehacer.log"))
    import fcntl

    fc = open(cerrojo, "w")
    try:
        fcntl.flock(fc, fcntl.LOCK_EX | fcntl.LOCK_NB)
    except OSError:
        sys.exit("vast_rehacer: ya hay otro orquestador en marcha")
    # lo que quedó en en_curso de una ejecución anterior vuelve a pendientes
    for p in glob.glob(os.path.join(EN_CURSO, "fue_*.json")):
        try:
            os.rename(p, os.path.join(COLA, os.path.basename(p)))
        except OSError:
            pass

    o = Orquestador(a)
    log(
        f"--- vast_rehacer · {a.maquinas} máquinas × {a.ranuras} ranuras · "
        f"tope {a.tope_usd} $ / {a.tope_horas} h · "
        f"crédito {o.gasto.credito0:.3f} $ · PID {os.getpid()} ---"
    )
    if o.gasto.credito0 < a.tope_usd + 0.5:
        log(
            f"aviso: el crédito ({o.gasto.credito0:.2f} $) apenas cubre el "
            "tope; manda el tope y el vigilante para a 1 $"
        )

    def salir(sig, _):
        raise KeyboardInterrupt(f"señal {sig}")

    signal.signal(signal.SIGTERM, salir)
    signal.signal(signal.SIGHUP, salir)
    arrancar_vigilante(a)
    try:
        o.latido()
        o.bucle()
    except KeyboardInterrupt as e:
        o.aceptando = False
        o.motivo = f"interrumpido ({e})"
        log("interrumpido:", e)
    except Exception as e:
        o.aceptando = False
        o.motivo = f"error: {e}"
        log("ERROR del orquestador:", e)
    finally:
        o.aceptando = False
        o.destruir_todo(o.motivo or "fin")
        fin = time.time() + 300
        for m in o.maquinas:
            m.join(max(1, fin - time.time()))
        # las comprobaciones pendientes se acaban (no necesitan las máquinas);
        # lo retenido sin comprobar se descarta
        o.parar_ctrl.set()
        o.hilo_ctrl.join(1800)
        for m in o.maquinas:
            for r in m.retenidas + ((m.duda or {}).get("retenidas_ok") or []):
                o.descartar(r, 3, "fin sin comprobar su máquina")
            m.retenidas = []
            m.duda = None
        # red de seguridad: cualquier instancia de este orquestador que
        # siguiera, fuera
        try:
            for x in instancias():
                if x.get("label") == ETIQUETA:
                    log("destruyendo instancia que seguía:", x.get("id"))
                    api("DELETE", f"/v0/instances/{x['id']}/")
        except Exception as e:
            log(
                "¡ATENCIÓN! no se pudo comprobar que no quede ninguna "
                "instancia:",
                e,
            )
        o.gasto.actualizar_credito()
        total_h = sum(m.audio_s for m in o.maquinas) / 3600
        log(
            f"--- fin · {sum(m.hechos for m in o.maquinas)} fuentes, "
            f"{total_h:.1f} h de audio · "
            f"estimado {o.gasto.estimado():.3f} $ · facturado "
            f"{o.gasto.facturado:.3f} $ · bajada del crédito (toda la "
            f"cuenta) {o.gasto.credito0 - o.gasto.credito:.3f} $ · "
            f"{(o.gasto.gastado() / total_h if total_h else 0) * 1000:.2f} "
            "$ por 1000 h de audio ---"
        )
        o.latido()


if __name__ == "__main__":
    main()
