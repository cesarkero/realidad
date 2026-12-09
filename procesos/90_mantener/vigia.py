"""Vigia de cargas de trabajo. Determinista, sin IA, sin claves.

Lo lanza cron cada 10 min (flock). Lee el monitor local (MONITOR_URL), procesos
(psutil), registros y, con tiempo maximo corto, el mini PC por ssh. Escribe
data/vigia.json (alertas activas) y anade al historico
data/registros/vigia/vigia.csv. Umbrales: modelo/monitor/vigia_reglas.csv.

Acciones automaticas (solo estas dos, idempotentes, registradas en
data/registros/vigia/vigia.log):
a) relanzar cola.sh (y cola_cpu.sh) del mini PC si no estan vivas;
b) relanzar un trabajador local muerto (cola de medios, servidores ASR,
   retranscripcion local) como unidad de
systemd (procesos/90_mantener/arrancar_systemd.sh <unidad>), si no hay marcador
PARAR, no se relanzo en la ultima hora y no lleva 3 relanzamientos en 6 h. La
cola, solo antes de su fecha de fin (modelo/calendario.csv). No gasta dinero, no
toca la base, no mata procesos. Parar el vigia: touch procesos/PARAR_VIGIA.
Prueba sin actuar: python3 -I procesos/90_mantener/vigia.py --seco"""

import csv, glob, json, os, subprocess, sys, time, urllib.request

import psutil

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
os.chdir(RAIZ)
# systemctl --user desde cron
os.environ.setdefault("XDG_RUNTIME_DIR", f"/run/user/{os.getuid()}")
SECO = "--seco" in sys.argv
AHORA = time.time()
F_REGLAS = "modelo/monitor/vigia_reglas.csv"
F_JSON = "data/vigia.json"
F_ESTADO = "data/vigia_estado.json"
D_VIGIA = "data/registros/vigia"
F_CSV = D_VIGIA + "/vigia.csv"
F_LOG = D_VIGIA + "/vigia.log"


# valores de este equipo: procesos/local.env.sh (lector común)
sys.path.insert(0, os.path.join(RAIZ, "procesos"))
from local_env import calendario, local as LOCAL  # noqa: E402

MONITOR = LOCAL("MONITOR_URL", "http://127.0.0.1:8003")
SSH_MP = LOCAL("MINIPC_SSH")  # alias ssh del mini PC; vacío = no se vigila


def reglas():
    r = {
        "gpu_uso_min": 30,
        "gpu_ventana_min": 15,
        "minipc_ocioso_min": 30,
        "vast_faltan_min": 30,
        "vast_sin_entregar_min": 20,
        "nube_sin_maquina_min": 20,
        "trabajador_sin_avanzar_min": 30,
        "reintentos_max": 3,
        "relanzar_espera_min": 60,
        "relanzar_max": 3,
    }
    try:
        with open(F_REGLAS, encoding="utf-8") as fh:
            for x in csv.DictReader(fh):
                r[x["regla"]] = float(x["valor"])
    except Exception:
        pass
    return r


def log(t):
    os.makedirs(D_VIGIA, exist_ok=True)
    with open(F_LOG, "a", encoding="utf-8") as fh:
        fh.write(time.strftime("%Y-%m-%d %H:%M:%S ") + t + "\n")


def get(ruta, t=8):
    try:
        with urllib.request.urlopen(MONITOR + ruta, timeout=t) as r:
            return json.loads(r.read())
    except Exception:
        return None


def mtime(f):
    try:
        return os.path.getmtime(f)
    except Exception:
        return None


def cmdlines():
    out = []
    for p in psutil.process_iter(["cmdline"]):
        try:
            out.append(" ".join(p.info["cmdline"] or []))
        except Exception:
            pass
    return out


def viva(cmds, *trozos):
    return any(all(t in c for t in trozos) for c in cmds)


# ----------------------------------------------------------- estado persistente
try:
    with open(F_ESTADO, encoding="utf-8") as fh:
        EST = json.load(fh)
except Exception:
    EST = {}
EST.setdefault("desde", {})
EST.setdefault("relanzados", {})
# clave -> dict(texto, orden, nivel); se activan tras cumplir su umbral de
# minutos
ALERTAS = {}
ESPERA = []  # lo que no es alerta: intencionado o sin trabajo («en espera»)
R = reglas()


def cond(clave, cierta, minutos, texto, orden, nivel="aviso"):
    """Anota la condicion; la alerta se activa cuando lleva `minutos`
    cumpliendose seguidos."""
    d = EST["desde"]
    if not cierta:
        d.pop(clave, None)
        return
    d.setdefault(clave, AHORA)
    if AHORA - d[clave] >= minutos * 60:
        ALERTAS[clave] = {
            "clave": clave,
            "texto": texto,
            "desde": d[clave],
            "orden": orden,
            "nivel": nivel,
        }


def alerta(clave, texto, orden, nivel="aviso"):
    cond(clave, True, 0, texto, orden, nivel)


def relanzar(nombre, cmd, texto_orden):
    """Relanza si no se hizo ya en la ultima hora; tras N en 6 h deja de
    hacerlo y alerta. Devuelve True si lanzo."""
    hist = [
        t for t in EST["relanzados"].get(nombre, []) if AHORA - t < 6 * 3600
    ]
    EST["relanzados"][nombre] = hist
    if len(hist) >= R["relanzar_max"]:
        alerta(
            "relanzar_tope_" + nombre,
            f"{nombre}: muere otra vez tras {len(hist)} relanzamientos; ya "
            "no se relanza",
            texto_orden,
            "grave",
        )
        return False
    if hist and AHORA - hist[-1] < R["relanzar_espera_min"] * 60:
        return False
    if SECO:
        log(f"[seco] relanzaria {nombre}")
        return False
    hist.append(AHORA)
    log(f"relanzo {nombre}")
    try:
        cmd()
    except Exception as e:
        log(f"fallo al relanzar {nombre}: {type(e).__name__}")
    return True


def unidad(nombre):
    """Arranca la unidad realidad-<nombre> con
    procesos/90_mantener/arrancar_systemd.sh (idempotente). Un servidor ASR
    con un solo carril caído sigue activo: entonces se lanza aparte
    realidad-<nombre>-<hora>, y los cerrojos de asr_servidor.sh solo
    arrancan el que falta."""
    if (
        nombre.startswith("asr")
        and subprocess.run(
            [
                "systemctl",
                "--user",
                "is-active",
                "--quiet",
                "realidad-" + nombre,
            ]
        ).returncode
        == 0
    ):
        arg = [
            "systemd-run",
            "--user",
            "--collect",
            "--quiet",
            f"--unit=realidad-{nombre}-{int(AHORA)}",
            "-p",
            f"WorkingDirectory={RAIZ}",
            "procesos/20_transcribir/asr_servidor.sh",
            nombre[3:],
        ]
    else:
        arg = ["bash", "procesos/90_mantener/arrancar_systemd.sh", nombre]
    subprocess.run(
        arg,
        cwd=RAIZ,
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        timeout=60,
    )


def base_salud():
    """Base SQLite: la real en data/base/ (carpeta que Insync ignora desde
    que se creó; la ruta antigua data/realidad.sqlite estaba sincronizada e
    Insync sustituyó su -shm el 29-11 y la corrompió; notas/plan_base.md),
    y sin «malformed» en lo nuevo del registro."""
    real = os.path.realpath("data/realidad.sqlite")
    if real != os.path.realpath("data/base/realidad.sqlite"):
        alerta(
            "base_fuera_de_sitio",
            "La base no está en data/base/ (data/realidad.sqlite debe ser un "
            "enlace a base/realidad.sqlite): en la ruta antigua Insync "
            "puede sustituir su -wal o -shm y corromperla",
            "notas/plan_base.md",
            "grave",
        )
    # solo lo añadido al registro desde la pasada anterior (la primera vez,
    # nada; si el registro se rehízo y es más corto, desde el principio)
    f = "data/registros/medios/registro.log"
    try:
        tam = os.path.getsize(f)
        pos = EST.get("registro_pos", tam)
        pos = 0 if pos > tam else pos
        with open(f, "rb") as fh:
            fh.seek(max(pos, tam - 2_000_000))
            nuevo = fh.read().decode("utf-8", "replace")
        EST["registro_pos"] = tam
    except OSError:
        return
    if "database disk image is malformed" in nuevo:
        alerta(
            "base_corrupta",
            "«database disk image is malformed» en el registro reciente: "
            "parar lo que escribe y comprobar la base",
            "PRAGMA quick_check; pasos en notas/plan_base.md",
            "grave",
        )
    # scripts que el diario lanza aparte y acabaron mal (lanzar() en
    # procesos/40_publicar/diario.R); la alerta sigue 24 h
    fallos = sorted({
        linea.split("[lanzar] FALLO ", 1)[1].split(":", 1)[0]
        for linea in nuevo.splitlines() if "[lanzar] FALLO " in linea
    })
    if fallos:
        EST["diario_lanzar"] = [AHORA, fallos]
    ult = EST.get("diario_lanzar")
    if ult and AHORA - ult[0] < 86400:
        alerta(
            "diario_lanzar",
            "El diario lanzó scripts que fallaron: " + ", ".join(ult[1]),
            'grep "\\[lanzar\\] FALLO" data/registros/medios/registro.log',
        )


def respaldo_salud():
    """Respaldo de la base (procesos/90_mantener/respaldo_bd.sh): avisa en
    grave si la última copia diaria buena tiene más de 30 h, si hay un
    ERROR o PARADO posterior a la última copia buena, o si queda una copia
    sospechosa por revisar (data/copias/sospechosas/)."""
    import datetime

    def hora(linea):
        try:
            return datetime.datetime.fromisoformat(linea.split(" ", 1)[0])
        except ValueError:
            return None

    ok = mal = None
    try:
        with open("data/registros/respaldo/respaldo.log", encoding="utf-8",
                  errors="replace") as fh:
            for linea in fh:
                if " ok diaria " in linea:
                    ok = hora(linea) or ok
                elif " ERROR" in linea or " PARADO" in linea:
                    mal = (hora(linea) or mal, linea.strip()[:160])
    except OSError:
        return
    ahora = datetime.datetime.now().astimezone()
    if ok is None or (ahora - ok).total_seconds() > 30 * 3600:
        alerta(
            "respaldo_viejo",
            "La última copia diaria buena de la base tiene más de 30 h",
            "procesos/90_mantener/respaldo_bd.sh; registro en "
            "data/registros/respaldo/respaldo.log",
            "grave",
        )
    if mal and mal[0] and (ok is None or mal[0] > ok):
        alerta(
            "respaldo_error",
            "El respaldo de la base falló después de la última copia buena: "
            + mal[1],
            "data/registros/respaldo/respaldo.log",
            "grave",
        )
    sosp = glob.glob("data/copias/sospechosas/*")
    if sosp:
        alerta(
            "respaldo_sospechosa",
            f"{len(sosp)} copia(s) sospechosa(s) de la base sin revisar en "
            "data/copias/sospechosas/ (el respaldo no rota mientras la base "
            "falle la comprobación de integridad)",
            "PRAGMA integrity_check; notas/plan_base.md",
            "grave",
        )


def main():
    if os.path.exists("procesos/PARAR_VIGIA"):
        return
    cmds = cmdlines()
    mon = get("/monitor.json")
    his = get("/historial.json") or []
    if not mon:
        alerta(
            "monitor_caido",
            "El monitor (procesos/90_mantener/monitor.py) no responde: sin "
            "el, el vigia no ve GPU, nube ni vast",
            "bash procesos/90_mantener/arrancar_systemd.sh monitor",
        )
    mon = mon or {}
    col = mon.get("colas") or {}
    reh = col.get("rehacer") or {}
    # cerrada: pasada acabada sin piezas útiles
    rehacer_pend = (
        bool(reh)
        and not reh.get("cerrada")
        and reh.get("hechas", 0) < reh.get("total", 0)
    )
    # Solo cuenta lo que la cola puede procesar ya: el monitor ya
    # excluye canales sin aprobar, lengua cooficial (apartar = 1), robots.txt,
    # YouTube (sin_yt) y capturas sin audio; eso va aparte, en col["bloqueado"].
    medios_pend = (
        sum((col.get("por_transcribir") or {}).values())
        + sum((col.get("por_capturar") or {}).values())
    ) > 0
    hay_trabajo = rehacer_pend or medios_pend

    base_salud()
    respaldo_salud()

    # 1. GPU local ociosa con trabajo pendiente
    v = [m for m in his if m.get("t", 0) >= AHORA - R["gpu_ventana_min"] * 60]
    for i in (0, 1):
        us = [m[f"g{i}"] for m in v if m.get(f"g{i}") is not None]
        med = sum(us) / len(us) if len(us) >= 10 else None
        cond(
            f"gpu_ociosa_{i}",
            med is not None and med < R["gpu_uso_min"] and hay_trabajo,
            0,
            f"GPU {i} al {med:.0f} % de media en {R['gpu_ventana_min']:.0f} "
            "min con trabajo pendiente"
            if med is not None
            else "",
            "Mirar si falta audio descargado, la cola esta en posproceso o "
            "un servidor ASR esta parado",
        )
        if (
            med is not None
            and med < R["gpu_uso_min"]
            and not hay_trabajo
            and mon
        ):
            blo = (
                "; ".join(
                    f"{b['motivo']} {b['n']}"
                    for b in (col.get("bloqueado") or [])
                )
                or "nada pendiente"
            )
            ESPERA.append(
                {
                    "texto": f"GPU {i} libre: sin trabajo que la cola pueda "
                    f"procesar (bloqueado: {blo})",
                    "tip": "No es capacidad parada: lo bloqueado necesita "
                    "una decision (aprobar canal, modelo de lengua "
                    "cooficial, robots.txt).",
                }
            )

    # 2. mini PC
    mp = minipc(cmds)
    # 3. vast
    orq = [
        c
        for c in cmds
        if "procesos/20_transcribir/vast_rehacer.py" in c and "--maquinas" in c
    ]
    vast = mon.get("vast") or {}
    maq = [m for m in (vast.get("maquinas") or [])]
    if orq and vast.get("ok"):
        pedidas = 4
        try:
            a = orq[0].split()
            pedidas = int(a[a.index("--maquinas") + 1])
        except Exception:
            pass
        cond(
            "vast_faltan",
            len(maq) < pedidas,
            R["vast_faltan_min"],
            f"vast: {len(maq)} de {pedidas} maquinas pedidas encendidas",
            "Mirar data/vast/rehacer.log; relanzar el orquestador con mas "
            "ofertas solo si el usuario lo aprueba (gasta)",
        )
        viejas = [
            m for m in maq if m.get("min", 0) >= R["vast_sin_entregar_min"]
        ]
        ult = (
            max(
                [
                    mtime(os.path.join("data/vast/salidas", f)) or 0
                    for f in os.listdir("data/vast/salidas")
                ]
                + [0]
            )
            if os.path.isdir("data/vast/salidas")
            else 0
        )
        cond(
            "vast_sin_entregar",
            bool(viejas) and AHORA - ult > R["vast_sin_entregar_min"] * 60,
            0,
            f"vast: {len(viejas)} maquinas encendidas sin entregar nada en "
            f"{R['vast_sin_entregar_min']:.0f} min",
            "Mirar data/vast/rehacer.log y el estado de los cargadores "
            "rehacer_vast",
        )
    else:
        cond("vast_faltan", False, 0, "", "")
        cond("vast_sin_entregar", False, 0, "", "")

    # 4. Google
    g = (mon.get("nube") or {}).get("google") or {}
    if g:
        enc = [m for m in g.get("maquinas", []) if m.get("estado") == "RUNNING"]
        cond(
            "nube_sin_maquina",
            g.get("pendiente", 0) > 0 and not enc,
            R["nube_sin_maquina_min"],
            f"Google: {g.get('pendiente', 0)} audios pendientes y ninguna "
            "maquina encendida",
            "Encender la maquina (procesos/20_transcribir/nube/); gasta, lo "
            "decide el usuario",
        )

    # 5. trabajadores locales: muertos (se relanzan) o sin avanzar
    def marcador(*fs):
        return any(os.path.exists(f) for f in fs)

    # sin fecha de fin (vacía en modelo/calendario.csv) = la cola no acaba
    fin_cola = calendario("cola_medios_fin")
    fecha_ok = fin_cola is None or AHORA < fin_cola
    trabajadores = [
        (
            "cola_medios",
            ("procesos/20_transcribir/cola_medios.sh",),
            ("procesos/PARAR_COLA",),
            medios_pend and fecha_ok,
            "cola-medios",
        ),
    ]
    for g_ in ("0", "1"):
        trabajadores.append(
            (
                f"asr_servidor_{g_}",
                (f"procesos/20_transcribir/asr_servidor.py {g_} whisper",),
                ("procesos/PARAR_ASR", f"procesos/PARAR_ASR.{g_}"),
                True,
                "asr" + g_,
            )
        )

    # rehacer_N que cerró limpio («--- fin rehacer_asr») porque se le acabó la
    # lista no está muerto: no se avisa ni se relanza hasta que haya una lista
    # más nueva que ese cierre
    def rehacer_acabado(n):
        try:
            ls_ = [
                l
                for l in open(
                    "data/medios/rehacer/rehacer.log", errors="replace"
                )
                .read()
                .splitlines()[-4000:]
                if l.startswith(f"[t{n}] ")
            ]
        except OSError:
            return False
        if (
            not ls_
            or "--- fin rehacer_asr" not in ls_[-1]
            or (len(ls_) > 1 and "Disco por debajo" in ls_[-2])
        ):
            return False
        try:
            fin = time.mktime(
                time.strptime(
                    ls_[-1].split("fin rehacer_asr ", 1)[1][:19],
                    "%Y-%m-%d %H:%M:%S",
                )
            )
        except (IndexError, ValueError):
            return False
        listas = glob.glob("data/medios/rehacer/lista_*.csv")
        return not any((mtime(x) or 0) > fin for x in listas)

    for n, g_ in (("1", "0"), ("2", "1")):
        trabajadores.append(
            (
                f"rehacer_{n}",
                (f"rehacer_asr.R", f"--args {n} {g_}"),
                ("procesos/PARAR_REHACER", f"procesos/PARAR_REHACER.{n}"),
                rehacer_pend and not rehacer_acabado(n),
                "rehacer" + n,
            )
        )
    for nombre, trozos, marcas, debe, uni in trabajadores:
        if viva(cmds, *trozos) and (
            not nombre.startswith("asr_servidor")
            or viva(cmds, trozos[0].replace("whisper", "voces"))
        ):
            continue
        if marcador(*marcas) or not debe:
            continue
        orden = f"bash procesos/90_mantener/arrancar_systemd.sh {uni}"
        if mon and relanzar(nombre, lambda: unidad(uni), orden):
            ALERTAS["muerto_" + nombre] = {
                "clave": "muerto_" + nombre,
                "texto": f"{nombre} estaba muerto: relanzado ahora",
                "desde": AHORA,
                "orden": orden,
                "nivel": "info",
            }
        else:
            alerta(
                "muerto_" + nombre,
                f"{nombre} muerto sin marcador PARAR",
                orden,
                "grave",
            )
    # servidor ASR: los dos carriles
    for g_ in ("0", "1"):
        for c in ("whisper", "voces"):
            ok = viva(cmds, f"procesos/20_transcribir/asr_servidor.py {g_} {c}")
            f = f"data/.asr_gpu{g_}.{c}.estado.json"
            m_ = mtime(f)
            try:
                e_ = json.load(open(f))
                ocupado = (
                    bool(e_.get("en_curso")) or (e_.get("en_cola") or 0) > 0
                )
            except Exception:
                ocupado = True
            # sin nada en curso ni en cola no escribe estado: no es estar parado
            if (
                ok
                and m_
                and ocupado
                and AHORA - m_ > R["trabajador_sin_avanzar_min"] * 60
            ):
                alerta(
                    f"asr_{g_}_{c}_quieto",
                    f"Servidor ASR GPU {g_} {c} vivo pero sin actualizar su "
                    "estado",
                    "Mirar data/registros/medios/asr_servidor.%s.log" % g_,
                )
    # sin avanzar su registro
    for nombre, log_, vivo in (
        (
            "rehacer",
            "data/medios/rehacer/rehacer.log",
            viva(cmds, "rehacer_asr.R") or viva(cmds, "rehacer_vast.R"),
        ),
        (
            "procesar.R",
            "data/registros/medios/cron.log",
            viva(cmds, "procesar.R") and not viva(cmds, "flock"),
        ),
    ):
        m_ = mtime(log_)
        cond(
            f"quieto_{nombre}",
            bool(
                vivo
                and m_
                and AHORA - m_ > R["trabajador_sin_avanzar_min"] * 60
            ),
            0,
            f"{nombre}: vivo pero su registro no avanza desde hace "
            f"{int((AHORA - (m_ or AHORA)) / 60)} min",
            f"Mirar {log_} y los procesos; puede estar atascado",
        )

    # 6. transcripciones que se reintentan siempre
    try:
        with open("data/medios/rehacer/rehacer.log", "rb") as fh:
            fh.seek(0, 2)
            n = fh.tell()
            fh.seek(max(0, n - 1500000))
            cuerpo = fh.read().decode("utf-8", "ignore")
        cuenta = {}
        for l in cuerpo.splitlines():
            # un «Rehecha tra_x» posterior pone su cuenta a cero (si
            # no, la alerta seguía tras arreglarlo)
            if l.startswith("Rehecha tra_") or "] Rehecha tra_" in l:
                cuenta.pop(l.split("Rehecha ", 1)[1].split(" ", 1)[0], None)
                continue
            if "] tra_" in l and ":" in l:
                k = l.split("] ", 1)[1].split(":", 1)[0]
                if k.startswith("tra_"):
                    cuenta.setdefault(k, [0, l.split(": ", 1)[-1][:60]])[0] += 1
        malas = {
            k: v_ for k, v_ in cuenta.items() if v_[0] >= R["reintentos_max"]
        }
        if malas:
            ks = sorted(malas, key=lambda k: -malas[k][0])
            alerta(
                "reintentos",
                f"{len(malas)} transcripciones fallan una y otra vez "
                f"({', '.join(ks[:4])}): {malas[ks[0]][1]}",
                "Arreglar la causa en rehacer_*.R o excluirlas de la lista "
                "de rehacer",
            )
        else:
            cond("reintentos", False, 0, "", "")
    except Exception:
        pass

    # salida
    activas = sorted(
        ALERTAS.values(),
        key=lambda a: (
            {"grave": 0, "aviso": 1, "info": 2}[a["nivel"]],
            a["desde"],
        ),
    )
    salida = {
        "generado": AHORA,
        "alertas": [
            {**a, "minutos": int((AHORA - a["desde"]) / 60)} for a in activas
        ],
        "espera": ESPERA,
        "seco": SECO,
    }
    if SECO:
        print(json.dumps(salida, ensure_ascii=False, indent=1))
        return
    os.makedirs(D_VIGIA, exist_ok=True)
    with open(F_JSON + ".tmp", "w", encoding="utf-8") as fh:
        json.dump(salida, fh, ensure_ascii=False, indent=1)
    os.replace(F_JSON + ".tmp", F_JSON)
    # histórico por meses: al cambiar de mes, el del anterior pasa a
    # vigia_<AAAA-MM>.csv y se empieza uno nuevo
    if os.path.exists(F_CSV):
        mes = time.strftime("%Y-%m", time.localtime(os.path.getmtime(F_CSV)))
        if mes != time.strftime("%Y-%m"):
            os.replace(F_CSV, f"{D_VIGIA}/vigia_{mes}.csv")
    nuevo = not os.path.exists(F_CSV)
    with open(F_CSV, "a", encoding="utf-8", newline="") as fh:
        w = csv.writer(fh)
        if nuevo:
            w.writerow(
                ["momento", "clave", "nivel", "minutos", "texto", "orden"]
            )
        for a in salida["alertas"]:
            w.writerow(
                [
                    time.strftime("%Y-%m-%dT%H:%M:%S", time.localtime(AHORA)),
                    a["clave"],
                    a["nivel"],
                    a["minutos"],
                    a["texto"],
                    a["orden"],
                ]
            )
        if not salida["alertas"]:
            w.writerow(
                [
                    time.strftime("%Y-%m-%dT%H:%M:%S", time.localtime(AHORA)),
                    "",
                    "ok",
                    0,
                    "sin alertas",
                    "",
                ]
            )
    with open(F_ESTADO + ".tmp", "w", encoding="utf-8") as fh:
        json.dump(EST, fh)
    os.replace(F_ESTADO + ".tmp", F_ESTADO)


def minipc(cmds):
    """Mini PC por ssh (tiempo maximo corto). Alerta si lleva ocioso o si
    cola.sh no vive; relanza cola.sh."""
    remoto = (
        "cd ~/trabajos 2>/dev/null || exit 3; "
        "flock -n .cola.lock true && echo VIDA=muerta || echo VIDA=viva; "
        "[ -f PARAR ] && echo PARAR=SI || echo PARAR=no; date +%s; "
        "{ [ -f cola_cpu.sh ] && flock -n .cola_cpu.lock true && echo "
        "CPU=muerta || echo CPU=viva; }; tail -q -n 60 cola.log "
        "cola_cpu.log 2>/dev/null | sort"
    )
    if not SSH_MP:
        return None
    try:
        r = subprocess.run(
            [
                "ssh",
                "-o",
                "ConnectTimeout=5",
                "-o",
                "BatchMode=yes",
                "-o",
                "StrictHostKeyChecking=yes",
                SSH_MP,
                remoto,
            ],
            capture_output=True,
            text=True,
            timeout=25,
        )
        L = r.stdout.splitlines()
        assert r.returncode == 0 and len(L) >= 3
    except Exception:
        alerta(
            "minipc_sin_conexion",
            "Mini PC: sin conexion ssh",
            f"Comprobar cable, ssh {SSH_MP} y que el equipo este encendido",
        )
        return None
    muerta = L[0] == "VIDA=muerta"
    parar = L[1] == "PARAR=SI"
    ahora_mp = int(L[2]) if L[2].isdigit() else AHORA
    # carril de CPU (cola_cpu.sh): misma regla de relanzar si muere
    # sin PARAR
    if len(L) > 3 and L[3].startswith("CPU="):
        cpu_muerta = L[3] == "CPU=muerta"
        L = L[:3] + L[4:]
        if cpu_muerta and not parar:

            def go_cpu():
                subprocess.run(
                    [
                        "ssh",
                        "-o",
                        "ConnectTimeout=5",
                        "-o",
                        "BatchMode=yes",
                        "-o",
                        "StrictHostKeyChecking=yes",
                        SSH_MP,
                        "cd ~/trabajos; setsid nohup bash cola_cpu.sh "
                        ">/dev/null 2>&1 </dev/null &",
                    ],
                    timeout=20,
                )

            if relanzar(
                "minipc_cola_cpu", go_cpu, "Relanzar cola_cpu.sh en el mini PC"
            ):
                ALERTAS["minipc_cpu_relanzada"] = {
                    "clave": "minipc_cpu_relanzada",
                    "texto": "Mini PC: cola_cpu.sh estaba muerta, relanzada "
                    "ahora",
                    "desde": AHORA,
                    "orden": "-",
                    "nivel": "info",
                }
            else:
                alerta(
                    "minipc_cpu_muerta",
                    "Mini PC: cola_cpu.sh no esta viva",
                    f"Relanzar a mano: ssh {SSH_MP} 'cd ~/trabajos; setsid "
                    "nohup bash cola_cpu.sh &'",
                    "grave",
                )
    if muerta and not parar:

        def go():
            subprocess.run(
                [
                    "ssh",
                    "-o",
                    "ConnectTimeout=5",
                    "-o",
                    "BatchMode=yes",
                    SSH_MP,
                    "cd ~/trabajos; setsid nohup bash cola.sh >/dev/null "
                    "2>&1 </dev/null &",
                ],
                timeout=20,
            )

        if relanzar("minipc_cola", go, "Relanzar cola.sh en el mini PC"):
            ALERTAS["minipc_cola_relanzada"] = {
                "clave": "minipc_cola_relanzada",
                "texto": "Mini PC: cola.sh estaba muerta, relanzada ahora",
                "desde": AHORA,
                "orden": "-",
                "nivel": "info",
            }
        else:
            alerta(
                "minipc_cola_muerta",
                "Mini PC: cola.sh no esta viva",
                f"Relanzar a mano: ssh {SSH_MP} 'cd ~/trabajos; setsid "
                "nohup bash cola.sh &'",
                "grave",
            )
        return
    # tarea abierta: la ultima linea de inicio/fin de un trabajo (no relleno) es
    # un inicio
    abiertas = set()
    fin_ts = None

    def ts(l):
        try:
            return time.mktime(time.strptime(l[:19], "%Y-%m-%dT%H:%M:%S"))
        except Exception:
            return None

    for l in L[3:]:
        if " inicio relleno" in l or " fin relleno" in l or "ocioso" in l:
            continue
        w = l.split()
        nom = w[2] if len(w) > 2 else ""
        if " inicio " in l:
            abiertas.add(nom)
        elif " fin " in l or "fallo" in l:
            abiertas.discard(nom)
            fin_ts = ts(l) or fin_ts
    # cola.log y cola_cpu.log juntos y por nombre de tarea: una tarea del carril
    # de CPU abierta también cuenta
    abierta = bool(abiertas)
    if not abierta and not parar:
        desde = fin_ts or AHORA
        if AHORA - desde >= R["minipc_ocioso_min"] * 60:
            # sin tarea asignada no es un fallo: «en espera»
            ESPERA.append(
                {
                    "texto": "Mini PC en espera: sin tarea abierta desde "
                    f"hace {int((AHORA - desde) / 60)} min (el relleno "
                    "no cuenta)",
                    "tip": "No hay trabajo asignado. Si lo hay, anadirlo a "
                    "~/trabajos/COLA.txt "
                    "(procesos/90_mantener/minipc/).",
                }
            )
            cond("minipc_ocioso", False, 0, "", "")
    else:
        cond("minipc_ocioso", False, 0, "", "")


if __name__ == "__main__":
    main()
