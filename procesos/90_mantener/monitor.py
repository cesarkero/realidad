"""Monitor de procesos en vivo.

Uso:  unidad systemd realidad-monitor
      (procesos/90_mantener/arrancar_systemd.sh).
Parar: systemctl --user stop realidad-monitor   (o touch procesos/PARAR_MONITOR)

Es solo para quien construye el proyecto: NO forma parte de la web pública. No
escribe ningún archivo en web/: guarda el estado en memoria y lo sirve en
http://<ip>:<puerto>/monitor.json, solo en las direcciones locales (WEB_IP_LAN,
WEB_IP_WG y 127.0.0.1; puerto de MONITOR_URL, en procesos/local.env.sh). La
barra «En construcción» (web/estilo/monitor.html) solo lo pide si la página se
abre desde una dirección privada; publicada, no hace nada. Muestra en directo:
CPU, RAM, disco, las dos GPU y qué tarea usa cada una, los procesos del
proyecto, las colas de trabajo, la nube y la última línea de cada registro. Si
el JSON tiene más de 60 s, la web no enseña el monitor.

Solo lee: /proc (psutil), nvidia-smi, la base en modo de solo lectura y los
registros. La nube se consulta cada 2 min con los CLI ya autenticados (gcloud,
az, aws), solo órdenes de listado; nunca credenciales. No guarda argumentos de
órdenes completos: cada proceso se resume en un nombre de tarea.
"""

import csv, functools, glob, json, os, re, shutil, sqlite3, subprocess, sys, threading
import time, urllib.parse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

import psutil

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
# direcciones y puertos de este equipo: procesos/local.env.sh
sys.path.insert(0, os.path.join(RAIZ, "procesos"))
from local_env import calendario, local  # noqa: E402

PUERTO = (
    urllib.parse.urlsplit(local("MONITOR_URL", "http://127.0.0.1:8003")).port
    or 8003
)
IPS = list(
    dict.fromkeys(
        x for x in (local("WEB_IP_LAN"), local("WEB_IP_WG"), "127.0.0.1") if x
    )
)
WEB_PUERTO = local("WEB_PUERTO", "8000")
AWS_REGION = local("AWS_REGION")  # vacía: no se consulta AWS
# vacía: no se calculan las horas de trabajo
CLAUDE_SESIONES = local("CLAUDE_SESIONES")
# contra DNS rebinding
HOSTS_OK = {f"{h}:{PUERTO}" for h in IPS + ["localhost"]}
ESTADO = {"json": b"{}", "hist": b"[]"}
# anillo en memoria: una muestra cada 30 s, últimas 6 h (/historial.json)
HIST = []
HIST_CADA, HIST_HORAS = 30, 6
PARAR = os.path.join(RAIZ, "procesos", "PARAR_MONITOR")
DB = os.path.join(RAIZ, "data", "realidad.sqlite")
LOGS = {  # tarea -> registro
    "Cola de medios": "data/registros/medios/cron.log",
    "Retranscripción": "data/medios/rehacer/rehacer.log",
    "Mítines YouTube": "data/registros/medios/mitines_yt.log",
    "Nube": "data/registros/medios/nube.log",
    "BORME": "fuentes/BORME/descarga.log",
}
# patrón de la orden -> (tarea, detalle)
TAREAS = [
    (r"py/asr_servidor\.py", "Servidor ASR"),
    (r"asr_servidor\.sh", "Servidor ASR (envoltorio)"),
    (r"(?<!\w)transcribir\.py", "Whisper (transcribir)"),
    (r"(?<!\w)diarizar\.py", "Separar voces (pyannote)"),
    (r"procesar\.R", "Cola de medios"),
    (r"cola_medios\.sh", "Cola de medios (bucle)"),
    (r"rehacer_asr", "Retranscripción"),
    (r"mitines_yt\.R", "Mítines YouTube"),
    (r"borme_descargar\.R", "BORME"),
    (r"continuo\.sh", "Nube (continuo)"),
    (r"nube_recoger", "Nube (recogida)"),
    (r"diario\.R", "Diario"),
    (r"notas_prensa", "Notas de prensa"),
    (r"hechos_exportar|exportar_publico|_exportar\(", "Exportación"),
    (r"quarto", "Render de la web"),
    (r"http\.server %s\b" % WEB_PUERTO, "Servidor web"),
    (r"etiquetar\.py", "Etiquetador"),
    (r"(?<!\w)monitor\.py", "Monitor"),
    (r"contexto_pasada\.py", "Contexto qwen3:8b (pasada)"),
    (r"llama-server", "Ollama (modelo local)"),
]
NUBE_CADA, DB_CADA = 120, 60
# Ritmo nominal por máquina de la nube (horas de audio por hora de máquina). L4
# medido con 3 trabajadores (~19 h/h); T4 estimado a la mitad.
RITMO_MAQUINA = {
    "g2-standard-8": 19,
    "g2-standard-4": 19,
    "g6.xlarge": 19,
    "g4dn.xlarge": 9,
    "Standard_NC4as_T4_v3": 9,
    "Standard_NC8as_T4_v3": 9,
}
ENCENDIDA = (
    "RUNNING",
    "STAGING",
    "PROVISIONING",
    "running",
    "pending",
    "VM running",
    "VM starting",
)


def corre(args, t=20):
    try:
        return subprocess.run(
            args, capture_output=True, text=True, timeout=t
        ).stdout
    except Exception:
        return ""


class _Mem:
    def __init__(self, rss):
        self.rss = rss


_ESC = {"t": 0.0, "cache": {}, "ticks": {}, "datos": {}}
_HZ = os.sysconf("SC_CLK_TCK")
_PAG = os.sysconf("SC_PAGE_SIZE")
_BOOT = psutil.boot_time()


def escanear(max_edad=2.0):
    """Todos los procesos en una sola pasada sobre /proc, compartida por
    cpu_top, procesos y asr_servidores. Lo fijo (orden, nombre, inicio) se lee
    una vez por proceso; cada vuelta solo se lee su /proc/<pid>/stat.
    Devuelve {pid: info} con los campos que usaba psutil.process_iter."""
    ahora = time.monotonic()
    if ahora - _ESC["t"] < max_edad and _ESC["datos"]:
        return _ESC["datos"]
    dt = ahora - _ESC["t"] if _ESC["t"] else 0
    antes, cache, nuevos, datos = _ESC["ticks"], _ESC["cache"], {}, {}
    for d in os.listdir("/proc"):
        if not d.isdigit():
            continue
        try:
            with open(f"/proc/{d}/stat", "rb") as fh:
                raw = fh.read().decode("utf-8", "replace")
        except OSError:
            continue
        i = raw.rfind(")")
        c = raw[i + 2 :].split()
        pid, inicio = int(d), c[19]
        try:
            ticks = int(c[11]) + int(c[12])
            rss = int(c[21]) * _PAG
        except (ValueError, IndexError):
            continue
        fijo = cache.get(pid)
        if fijo is None or fijo["inicio"] != inicio:
            try:
                with open(f"/proc/{d}/cmdline", "rb") as fh:
                    cmd = [
                        x.decode("utf-8", "replace")
                        for x in fh.read().split(b"\0")
                        if x
                    ]
            except OSError:
                cmd = []
            fijo = {
                "inicio": inicio,
                "name": raw[raw.find("(") + 1 : i],
                "cmdline": cmd,
                "create_time": _BOOT + int(inicio) / _HZ,
            }
        nuevos[pid] = fijo
        uso = 0.0
        if dt and pid in antes and antes[pid][0] == inicio:
            uso = 100.0 * (ticks - antes[pid][1]) / _HZ / dt
        _ESC["ticks"][pid] = (inicio, ticks)
        datos[pid] = {
            "pid": pid,
            "ppid": int(c[1]),
            "name": fijo["name"],
            "cmdline": fijo["cmdline"],
            "create_time": fijo["create_time"],
            "cpu_percent": uso,
            "memory_info": _Mem(rss),
        }
    for pid in set(_ESC["ticks"]) - set(datos):
        del _ESC["ticks"][pid]
    _ESC["cache"], _ESC["datos"], _ESC["t"] = nuevos, datos, ahora
    return datos


_TAREA = {}


def tarea_de(cmd):
    if cmd in _TAREA:
        return _TAREA[cmd]
    r = next((n for pat, n in TAREAS if re.search(pat, cmd)), None)
    if len(_TAREA) > 5000:
        _TAREA.clear()
    _TAREA[cmd] = r
    return r


def gpus():
    out = corre(
        [
            "nvidia-smi",
            "--query-gpu=index,uuid,name,utilization.gpu,memory.used,"
            "memory.total,temperature.gpu,power.draw,power.limit",
            "--format=csv,noheader,nounits",
        ]
    )
    g, por_uuid = [], {}
    for l in out.strip().splitlines():
        # sin GPU legible (p. ej. «Driver/library version mismatch» tras una
        # actualización del controlador): el monitor sigue sin GPU
        campos = [x.strip() for x in l.split(",")]
        if len(campos) != 9:
            continue
        i, uuid, nombre, u, mu, mt, te, p, pl = campos
        d = {
            "i": int(i),
            "nombre": nombre.replace("NVIDIA GeForce ", ""),
            "uso": float(u),
            "mem": float(mu),
            "mem_total": float(mt),
            "temp": float(te),
            "w": float(p) if p not in ("[N/A]", "") else None,
            "w_max": float(pl) if pl not in ("[N/A]", "") else None,
            "procesos": [],
        }
        g.append(d)
        por_uuid[uuid] = d
    out = corre(
        [
            "nvidia-smi",
            "--query-compute-apps=pid,gpu_uuid,used_memory",
            "--format=csv,noheader,nounits",
        ]
    )
    pid_gpu = {}
    for l in out.strip().splitlines():
        try:
            pid, uuid, mem = [x.strip() for x in l.split(",")]
            pid_gpu[int(pid)] = (por_uuid[uuid], float(mem))
        except Exception:
            pass
    # uso de cómputo por proceso (nvidia-smi pmon, solo lectura): (gpu, pid) ->
    # % de SM
    PMON.clear()
    for l in corre(["nvidia-smi", "pmon", "-c", "1", "-s", "u"]).splitlines():
        c = l.split()
        if len(c) >= 5 and not l.startswith("#") and c[1].isdigit():
            try:
                PMON[(int(c[0]), int(c[1]))] = (
                    float(c[3]) if c[3] != "-" else 0.0
                )
            except ValueError:
                pass
    return g, pid_gpu


PMON = {}


_OLL = {"t": 0.0, "v": None}


def _cliente_ollama():
    """Script que está llamando ahora a ollama (conexión local al 11434), o
    None (se consulta como mucho cada 10 s)."""
    if time.time() - _OLL["t"] < 10:
        return _OLL["v"]
    v = None
    try:
        for c in psutil.net_connections("tcp"):
            if c.raddr and c.raddr.port == 11434 and c.pid:
                cmd = " ".join(psutil.Process(c.pid).cmdline())
                m = re.search(r"(py/\w+\.py|\w+\.R)\b", cmd)
                v = m.group(1) if m else "otro programa"
                break
    except Exception:
        pass
    _OLL["t"], _OLL["v"] = time.time(), v
    return v


def _modelos_ollama():
    try:
        import urllib.request

        with urllib.request.urlopen(
            "http://127.0.0.1:11434/api/ps", timeout=2
        ) as r:
            ms = json.loads(r.read().decode()).get("models") or []
        return [
            (m.get("name"), m.get("size_vram") or 0)
            for m in ms
            if m.get("name")
        ]
    except Exception:
        return []


def gpu_nombres(g, pid_gpu):
    """Completa g[i]['procesos'] con TODO proceso que tenga memoria en la
    GPU (nunca un anónimo), marca los ociosos y los ajenos al proyecto y
    dice qué origina la carga."""
    listados = {
        p.get("pid") for gi in g for p in gi["procesos"] if p.get("pid")
    }
    cli = None
    for pid, (gi, mem) in pid_gpu.items():
        if pid in listados:
            continue
        try:
            pr = psutil.Process(pid)
            cmd = " ".join(pr.cmdline() or [])
            nom = pr.name()
        except Exception:
            continue
        sm = PMON.get((gi["i"], pid))
        if "ollama" in cmd or nom == "llama-server":
            todos = _modelos_ollama()
            # el modelo cuyo tamaño en VRAM se parece más a la
            # memoria del proceso
            ms = (
                [min(todos, key=lambda t: abs(t[1] - mem * 2**20))[0]]
                if todos
                else []
            )
            cli = cli or _cliente_ollama()
            e = {
                "tarea": "ollama · "
                + (", ".join(ms) if ms else "modelo cargado"),
                "pieza": ("lanzado por " + cli)
                if cli
                else "sin cliente ahora (ocioso)",
                "para": cli,
                "ajeno": False,
                "ocioso": not cli and not sm,
            }
        elif tarea_de(cmd):
            e = {
                "tarea": tarea_de(cmd),
                "pieza": "",
                "para": None,
                "ajeno": False,
                "ocioso": not sm,
            }
        else:
            e = {
                "tarea": "otro proceso (ajeno)",
                "pieza": "no es del proyecto",
                "para": None,
                "ajeno": True,
                "ocioso": not sm,
            }
        e.update(pid=pid, mem=mem, sm=sm)
        gi["procesos"].append(e)
    for gi in g:
        # escritorio: un solo renglón con la suma de memoria
        esc = [p for p in gi["procesos"] if p["tarea"] == "escritorio"]
        if len(esc) > 1:
            gi["procesos"] = [
                p for p in gi["procesos"] if p["tarea"] != "escritorio"
            ] + [
                dict(
                    esc[0],
                    pieza=f"{len(esc)} procesos gráficos",
                    mem=sum(p["mem"] for p in esc),
                )
            ]
        for p in gi["procesos"]:
            if p["tarea"].startswith("ASR ") and p.get("pieza") == "libre":
                p["ocioso"] = True
        # atribución de la carga: el que más SM usa; si pmon no lo da, el único
        # no ocioso
        c = None
        if gi["uso"] >= 10:
            con_sm = [p for p in gi["procesos"] if (p.get("sm") or 0) > 0]
            if con_sm:
                c = max(con_sm, key=lambda p: p["sm"])
            else:
                act = [p for p in gi["procesos"] if not p.get("ocioso")]
                c = act[0] if len(act) == 1 else None
        gi["carga_de"] = (
            {
                "tarea": c["tarea"],
                "ajeno": bool(c.get("ajeno")),
                "pieza": c.get("pieza"),
            }
            if c
            else (
                {"tarea": "no identificada", "ajeno": None, "pieza": ""}
                if gi["uso"] >= 10
                else None
            )
        )


_titulos = {}


def pieza_de(cmd, con):
    """Título y canal de la pieza que se está procesando (por el nombre del
    audio)."""
    m = re.search(r"(pie_[0-9a-f]{8,})", cmd) or re.search(
        r"(fue_[0-9a-f]{8,})", cmd
    )
    if not m or con is None:
        return None
    k = m.group(1)
    if k not in _titulos:
        try:
            if k.startswith("pie_"):
                r = con.execute(
                    "SELECT titulo, canal_id, duracion_s FROM pieza WHERE "
                    "id = ?",
                    (k,),
                ).fetchone()
            else:
                r = con.execute(
                    "SELECT p.titulo, p.canal_id, p.duracion_s FROM pieza p "
                    "WHERE p.fuente_id = ? LIMIT 1",
                    (k,),
                ).fetchone()
            _titulos[k] = (
                {
                    "id": k,
                    "titulo": r[0],
                    "canal": r[1],
                    "min": round((r[2] or 0) / 60),
                }
                if r
                else {"id": k}
            )
        except Exception:
            return {"id": k}
    return _titulos[k]


# (gpu, carril) -> JSON de estado del servidor ASR (se rellena en
# asr_servidores)
ASR_ESTADO = {}


def asr_servidores(con):
    """Servidores ASR persistentes
    (procesos/20_transcribir/asr_servidor.py): uno por GPU y carril. El JSON
    de estado solo se reescribe al cambiar de trabajo, así que «viva» = su
    proceso existe (no la fecha del fichero)."""
    import glob

    vivos = set()
    for pid, i in escanear().items():
        if re.match(
            r"\S*python\S*\s+(-I\s+)?\S*py/asr_servidor\.py",
            " ".join(i["cmdline"]),
        ):
            vivos.add(pid)
    ahora, out = time.time(), []
    for f in sorted(
        glob.glob(os.path.join(RAIZ, "data", ".asr_gpu*.estado.json"))
    ):
        try:
            e = json.load(open(f, encoding="utf-8"))
        except Exception:
            continue
        ASR_ESTADO[(str(e.get("gpu")), e.get("carril"))] = e
        c, viva = (
            e.get("en_curso"),
            e.get("pid") in vivos and not e.get("parado"),
        )
        pz = pieza_de(c.get("audio") or "", con) if c else None
        x = {
            "gpu": int(e.get("gpu", 0)),
            "carril": e.get("carril"),
            "viva": bool(viva),
            "hechos": e.get("hechos", 0),
            "fallidos": e.get("fallidos", 0),
            "en_cola": e.get("en_cola", 0),
            "x_tiempo_real": round(e["audio_s"] / e["gpu_s"])
            if e.get("gpu_s")
            else None,
            "audio_h": round(e.get("audio_s", 0) / 3600, 1),
            "desde": e.get("desde"),
            "estado_hace": round(ahora - (e.get("actualizado") or ahora)),
        }
        if c and viva:
            x["en_curso"] = {
                "pieza": (pz or {}).get("titulo") or (pz or {}).get("id"),
                "canal": (pz or {}).get("canal"),
                "min": (pz or {}).get("min"),
                "para": "Retranscripción"
                if c.get("prio") == 1
                else "Cola de medios",
                "segundos": round(ahora - c.get("desde", ahora)),
                "largo": ahora - c.get("desde", ahora) > 1800,
            }
        out.append(x)
    return sorted(out, key=lambda x: (x["gpu"], x["carril"]))


def _padres(ps, i):
    """Ascendientes de un proceso, del padre hacia arriba."""
    vistos = set()
    while i["ppid"] in ps and i["ppid"] not in vistos:
        vistos.add(i["ppid"])
        i = ps[i["ppid"]]
        yield i


def _cwd(p):
    try:
        return p.cwd()
    except Exception:
        return None


def _nombre_cpu(cmd, comm):
    """Nombre legible sin rutas ni argumentos: tarea conocida, o el script
    (solo su nombre), o el programa."""
    t = tarea_de(cmd)
    m = re.search(r"([\w.-]+\.(?:R|py|sh|qmd))(?:\s|$)", cmd)
    if t:
        return t + (f" ({m.group(1)})" if m and m.group(1) not in t else "")
    return m.group(1) if m else comm


_USS = {}


def cpu_top(n=6):
    """Procesos que más CPU usan. Los hijos con la misma orden
    que su padre (forks de mclapply) se suman bajo el padre. No se lee el
    entorno ni se muestran argumentos."""
    ps = escanear()

    def raiz(pid):
        i = ps[pid]
        cmd = i["cmdline"]
        while i["ppid"] in ps and ps[i["ppid"]]["cmdline"] == cmd and cmd:
            i = ps[i["ppid"]]
        return i["pid"]

    gr = {}
    for pid, i in ps.items():
        cmd = " ".join(i["cmdline"] or [])
        if (
            not cmd
            or re.match(r"(/usr)?(/bin/)?sh -c ", cmd)
            or i["name"] in ("flock", "bash", "sh", "systemd-run")
        ):
            continue
        g = gr.setdefault(
            raiz(pid), {"cpu": 0.0, "ram": 0.0, "n": 0, "pids": []}
        )
        g["pids"].append(pid)
        g["cpu"] += i["cpu_percent"] or 0
        g["ram"] += (i["memory_info"].rss if i["memory_info"] else 0) / 2**20
        g["n"] += 1
    for k in [k for k, v in _USS.items() if time.time() - v[0] > 300]:
        del _USS[k]
    out = []
    for r, g in gr.items():
        i = ps[r]
        cmd = " ".join(i["cmdline"] or [])
        if g["cpu"] < 2:
            continue
        # los forks comparten memoria: USS = memoria propia de cada
        # uno, sin contar lo compartido (si no se puede leer, RSS)
        # (leer smaps es caro: se repite cada 30 s por grupo)
        if g["n"] > 1:
            clave = tuple(sorted(g["pids"]))
            c = _USS.get(clave)
            if c is None or time.time() - c[0] > 30:
                tot = 0
                for q in g["pids"]:
                    try:
                        tot += psutil.Process(q).memory_full_info().uss
                    except Exception:
                        # sin permiso: estimación baja
                        tot += (
                            ps[q]["memory_info"].rss
                            if ps[q]["memory_info"]
                            else 0
                        ) * 0.1
                c = (time.time(), tot / 2**20)
                _USS[clave] = c
            g["ram"] = c[1]
        propio = bool(tarea_de(cmd)) or RAIZ in cmd
        out.append(
            {
                "nombre": _nombre_cpu(cmd, i["name"]),
                "cpu": round(g["cpu"]),
                "ram": round(g["ram"]),
                "n": g["n"],
                "desde": i["create_time"],
                "ajeno": not propio,
            }
        )
    return sorted(out, key=lambda x: -x["cpu"])[:n]


def procesos(pid_gpu, con):
    filas = {}
    # cwd aparte: psutil lanza FileNotFoundError si el proceso muere entre
    # medias
    ps = escanear()
    for p_pid, p_info in ps.items():
        try:
            cmd = " ".join(p_info["cmdline"] or [])
            # envoltorio de system(): ya cuenta su hijo
            if re.match(r"(/usr)?(/bin/)?sh -c ", cmd):
                continue
            t = tarea_de(cmd)
            # el bash/flock del servidor: ya cuenta su python
            if not t or t == "Servidor ASR (envoltorio)":
                continue
            if t == "Servidor ASR" and not re.match(
                r"\S*python\S*\s+(-I\s+)?\S*py/asr_servidor\.py", cmd
            ):
                continue
            if (
                t in ("Render de la web", "Exportación", "Servidor web")
                and RAIZ not in cmd
                and RAIZ not in (_cwd(psutil.Process(p_pid)) or "")
            ):
                continue
            f = filas.setdefault(
                t,
                {
                    "tarea": t,
                    "pids": [],
                    "desde": p_info["create_time"],
                    "cpu": 0.0,
                    "ram": 0.0,
                    "gpu": set(),
                    "piezas": [],
                },
            )
            f["pids"].append(p_info["pid"])
            f["desde"] = min(f["desde"], p_info["create_time"])
            f["cpu"] += p_info["cpu_percent"] or 0
            f["ram"] += (
                p_info["memory_info"].rss if p_info["memory_info"] else 0
            ) / 2**20
            if p_info["pid"] in pid_gpu:
                f["gpu"].add(pid_gpu[p_info["pid"]][0]["i"])
            pz = (
                pieza_de(cmd, con)
                if t.startswith(("Whisper", "Separar"))
                else None
            )
            # su trabajo en curso está en su JSON de estado, no en la orden
            if t == "Servidor ASR":
                m = re.search(r"asr_servidor\.py\s+(\d+)\s+(\w+)", cmd)
                g = pid_gpu.get(p_info["pid"])
                if m and g:
                    sv = (ASR_ESTADO.get((m.group(1), m.group(2))) or {}).get(
                        "en_curso"
                    ) or {}
                    pz2 = pieza_de(sv.get("audio") or "", con) or {}
                    g[0]["procesos"].append(
                        {
                            "pid": p_info["pid"],
                            "tarea": f"ASR {m.group(2)}",
                            "mem": g[1],
                            "pieza": (
                                pz2.get("titulo") or pz2.get("id") or "libre"
                            )
                            if sv
                            else "libre",
                            "para": "Retranscripción"
                            if sv.get("prio") == 1
                            else "Cola de medios"
                            if sv
                            else None,
                        }
                    )
            if pz:
                # ¿quién lo lanzó? (la cola o la retranscripción)
                quien = None
                for a in _padres(ps, p_info):
                    quien = tarea_de(" ".join(a["cmdline"] or []))
                    if quien and not quien.startswith(("Whisper", "Separar")):
                        break
                g = pid_gpu.get(p_info["pid"])
                pz = dict(
                    pz,
                    gpu=g[0]["i"] if g else None,
                    para=quien,
                    desde=p_info["create_time"],
                )
                f["piezas"].append(pz)
                if g:
                    g[0]["procesos"].append(
                        {
                            "pid": p_info["pid"],
                            "tarea": t,
                            "mem": g[1],
                            "pieza": pz.get("titulo") or pz["id"],
                            "para": quien,
                        }
                    )
        except (psutil.NoSuchProcess, psutil.AccessDenied):
            continue
    out = []
    for f in filas.values():
        f["n"] = len(f["pids"])
        f["gpu"] = sorted(f["gpu"])
        f["cpu"] = round(f["cpu"])
        f["ram"] = round(f["ram"])
        del f["pids"]
        out.append(f)
    return sorted(out, key=lambda f: (-len(f["gpu"]), -f["cpu"]))


_ULT = {}


def ultima_linea(ruta):
    """Última línea útil de un registro (sin barras de progreso) y, si la
    hay, el avance."""
    r = os.path.join(RAIZ, ruta)
    try:
        st = os.stat(r)
        c = _ULT.get(ruta)
        if c and c[0] == (st.st_mtime_ns, st.st_size):
            return c[1]
        with open(r, "rb") as fh:
            fh.seek(max(0, st.st_size - 65536))
            txt = fh.read().decode("utf-8", "replace")
    except OSError:
        return None
    avance = None
    m = re.findall(r"(\d+(?:\.\d+)?) / (\d+(?:\.\d+)?) s", txt[-4000:])
    if m:
        a, b = map(float, m[-1])
        avance = round(100 * a / b) if b else None
    # barras de progreso de Whisper
    txt = re.sub(r"\s*\d+(?:\.\d+)? / \d+(?:\.\d+)? s", " ", txt)
    lineas = [l.strip() for l in re.split(r"[\r\n]+", txt) if l.strip()]
    lineas = [
        l
        for l in lineas
        if not re.search(
            r"UserWarning|std = sequences|warnings\.warn|site-packages|"
            r"github\.com|^\(Triggered",
            l,
        )
    ]
    linea = lineas[-1][:220] if lineas else ""
    res = {"linea": linea, "mod": st.st_mtime, "avance": avance}
    _ULT[ruta] = ((st.st_mtime_ns, st.st_size), res)
    return res


def canales_apartados():
    """Canales con apartar = 1 en modelo/transcripcion/idioma_canal.csv
    (lengua cooficial: esperan un modelo propio; la cola no los toca)."""
    try:
        with open(
            os.path.join(RAIZ, "modelo", "transcripcion", "idioma_canal.csv"),
            encoding="utf-8",
        ) as fh:
            return sorted(
                r["canal"]
                for r in csv.DictReader(fh)
                if (r.get("apartar") or "").strip() == "1"
            )
    except Exception:
        return []


def _lista_sql(xs):
    return ",".join("'" + x.replace("'", "") + "'" for x in xs) or "''"


# Lo que la cola puede procesar ya ya: canal activo, sin apartar por
# lengua, no YouTube (sin_yt) y con audio. Lo demás es «bloqueado: motivo», no
# capacidad parada.
def filtros_cola():
    ap = _lista_sql(canales_apartados())
    capt = f"""p.estado = 'capturar' AND p.tipo_pieza IS NOT NULL
               AND p.url NOT LIKE '%youtu%'
               AND p.canal_id IN (SELECT id FROM canal WHERE estado = 'activo')
               AND p.canal_id NOT IN ({ap})"""
    trans = f"""NOT EXISTS (SELECT 1 FROM transcripcion t
               WHERE t.fuente_id = f.id) AND p.tipo_pieza IS NOT NULL
               AND NOT EXISTS (SELECT 1 FROM nube_lote n
               WHERE n.fuente_id = f.id AND n.estado = 'subida')
               AND p.canal_id NOT IN ({ap})
               AND coalesce(lower(f.ruta_archivo), '') NOT GLOB '*.jp*g'
               AND coalesce(lower(f.ruta_archivo), '') NOT GLOB '*.png'"""
    return capt, trans, ap


def bloqueado(con):
    """Trabajo que existe pero la cola no puede hacer: [{motivo, n, tip}]."""
    q = lambda s: con.execute(s).fetchall()
    ap = _lista_sql(canales_apartados())
    B = []
    (n,) = (
        q(f"""SELECT count(*) FROM fuente f JOIN pieza p ON p.fuente_id = f.id
              WHERE NOT EXISTS (SELECT 1 FROM transcripcion t
              WHERE t.fuente_id = f.id)
              AND p.tipo_pieza IS NOT NULL AND p.canal_id IN ({ap})""")[0:1][0]
    )
    (n2,) = q(
        f"""SELECT count(*) FROM pieza WHERE estado = 'capturar'
            AND tipo_pieza IS NOT NULL AND url NOT LIKE '%youtu%'
            AND canal_id IN ({ap})"""
    )[0:1][0]
    if n + n2:
        B.append(
            {
                "motivo": "lengua cooficial",
                "n": n + n2,
                "tip": "Canales con apartar = 1 en "
                "modelo/transcripcion/idioma_canal.csv (catalán, "
                "euskera, gallego): esperan un modelo de esa lengua.",
            }
        )
    sin = q(f"""SELECT p.canal_id, count(*) FROM pieza p JOIN canal c
              ON c.id = p.canal_id WHERE p.estado = 'capturar'
              AND p.tipo_pieza IS NOT NULL
              AND p.url NOT LIKE '%youtu%' AND c.estado <> 'activo'
              AND p.canal_id NOT IN ({ap}) GROUP BY 1 ORDER BY 2 DESC""")
    if sin:
        ser = sum(k for c_, k in sin if "ser" in c_)
        sa = sum(k for c_, k in sin) - ser
        if sa:
            B.append(
                {
                    "motivo": "canal sin aprobar",
                    "n": sa,
                    "tip": "Piezas «capturar» de canales en estado "
                    "pendiente (no activos): "
                    + ", ".join(
                        f"{c_} {k}" for c_, k in sin if "ser" not in c_
                    )[:200]
                    + ". Los activa quien lo gestiona.",
                }
            )
        if ser:
            B.append(
                {
                    "motivo": "robots.txt de la SER",
                    "n": ser,
                    "tip": "El audio de la SER sale de "
                    "prisa-es.mc.tritondigital.com (Disallow: /): no se "
                    "descarga.",
                }
            )
    (im,) = (
        q("""SELECT count(*) FROM fuente f JOIN pieza p ON p.fuente_id = f.id
              WHERE NOT EXISTS (SELECT 1 FROM transcripcion t
              WHERE t.fuente_id = f.id)
              AND p.tipo_pieza IS NOT NULL
              AND (lower(coalesce(f.ruta_archivo, '')) GLOB '*.jp*g'
              OR lower(coalesce(f.ruta_archivo, '')) GLOB '*.png')""")[0:1][0]
    )
    if im:
        B.append(
            {
                "motivo": "captura sin audio",
                "n": im,
                "tip": "La captura es una imagen, no hay audio que "
                "transcribir.",
            }
        )
    return B


def rehacer_cerrada():
    """La última pasada de retranscripción acabó limpia («fin
    rehacer_asr») y no hay proceso. Entonces el total del registro son filas
    de la lista, no trabajo útil (solo se rehacen las que superan el
    umbral)."""
    try:
        t = open(
            os.path.join(RAIZ, LOGS["Retranscripción"]),
            encoding="utf-8",
            errors="replace",
        ).read()[-60000:]
        viva = any(
            "rehacer_asr" in " ".join(p["cmdline"])
            for p in escanear().values()
        )
        return (not viva) and t.rfind("fin rehacer_asr") > t.rfind(
            "--- rehacer_asr"
        )
    except Exception:
        return False


def colas(con):
    c = {}
    if con is None:
        return c
    q = lambda s: con.execute(s).fetchall()
    try:
        fc, ft, _ = filtros_cola()
        c["por_transcribir"] = dict(
            q(
                "SELECT p.tipo_pieza, count(*) FROM fuente f JOIN pieza p "
                f"ON p.fuente_id = f.id WHERE {ft} GROUP BY 1"
            )
        )
        c["por_capturar"] = dict(
            q(
                f"SELECT p.tipo_pieza, count(*) FROM pieza p WHERE {fc} "
                "GROUP BY 1"
            )
        )
        c["bloqueado"] = bloqueado(con)
        c["por_capturar_yt"] = q(
            "SELECT count(*) FROM pieza WHERE estado = 'capturar' AND "
            "tipo_pieza IS NOT NULL AND url LIKE '%youtu%'"
        )[0][0]
        c["en_nube"] = q(
            "SELECT count(*), round(coalesce(sum(duracion_s), 0) / 3600.0) "
            "FROM nube_lote WHERE estado = 'subida'"
        )[0]
        c["hechas_24h"] = q(
            "SELECT count(*), round(coalesce(sum(duracion_s), 0) / 3600.0) "
            "FROM transcripcion WHERE creado_en >= "
            "strftime('%Y-%m-%dT%H:%M:%SZ', 'now', '-1 day')"
        )[0]
        c["ultima"] = q("SELECT max(creado_en) FROM transcripcion")[0][0]
    except Exception as e:
        c["error"] = str(e)[:120]
    # retranscripción: «[n/N · grupo g · x %]»
    r = ultima_linea(LOGS["Retranscripción"])
    if r:
        m = re.findall(
            r"\[(\d+)/(\d+) · grupo (\d)",
            open(
                os.path.join(RAIZ, LOGS["Retranscripción"]),
                encoding="utf-8",
                errors="replace",
            ).read()[-20000:],
        )
        if m:
            n, N, g = m[-1]
            c["rehacer"] = {"hechas": int(n), "total": int(N), "grupo": int(g)}
        if m and rehacer_cerrada():
            c["rehacer"]["cerrada"] = True
    return c


@functools.lru_cache(maxsize=8192)
def _ts(s):
    try:
        return time.mktime(time.strptime(s[:19], "%Y-%m-%d %H:%M:%S"))
    except Exception:
        return None


def _leer(ruta, n=400000):
    try:
        with open(os.path.join(RAIZ, ruta), "rb") as fh:
            fh.seek(0, 2)
            t = fh.tell()
            fh.seek(max(0, t - n))
            return fh.read().decode("utf-8", "replace")
    except OSError:
        return ""


def plan(con, nube_estado, procs):
    """Trabajos con su fin previsto. Se recalcula cada 30 s: si se enciende
    o apaga una máquina de la nube, cambia el ritmo y con él la hora de
    fin."""
    ahora, T, H = time.time(), [], []
    if con is None:
        return {"trabajos": T, "hitos": H}
    q = lambda s: con.execute(s).fetchall()
    ventana = 3  # horas para medir ritmos
    desde = f"strftime('%Y-%m-%dT%H:%M:%SZ', 'now', '-{ventana} hours')"
    try:
        local = (
            q(f"""SELECT coalesce(sum(t.duracion_s), 0) / 3600.0
                  FROM transcripcion t WHERE t.creado_en >= {desde}
                  AND NOT EXISTS (SELECT 1 FROM nube_lote n
                  WHERE n.fuente_id = t.fuente_id)""")[0][0]
            / ventana
        )
        nube_medida = (
            q(
                "SELECT coalesce(sum(duracion_s), 0) / 3600.0 FROM "
                f"nube_lote WHERE recogido_en >= {desde}"
            )[0][0]
            / ventana
        )
        media = (
            q(
                "SELECT avg(duracion_s) FROM pieza WHERE estado = "
                "'capturar' AND duracion_s > 0"
            )[0][0]
            or 3600
        )
        fc, ft, _ = filtros_cola()
        capt = q(
            f"SELECT coalesce(sum(coalesce(p.duracion_s, {media})), 0) / "
            f"3600.0, count(*) FROM pieza p WHERE {fc}"
        )[0]
        trans = q(
            f"SELECT coalesce(sum(coalesce(p.duracion_s, {media})), 0) / "
            "3600.0 FROM fuente f JOIN pieza p ON p.fuente_id = f.id "
            f"WHERE {ft}"
        )[0][0]
        en_nube = q(
            "SELECT coalesce(sum(duracion_s), 0) / 3600.0 FROM nube_lote "
            "WHERE estado = 'subida'"
        )[0][0]
    except Exception as e:
        return {"trabajos": T, "hitos": H, "error": str(e)[:120]}
    maquinas = []
    for prov, x in (nube_estado or {}).items():
        if isinstance(x, dict):
            for m in x.get("maquinas", []):
                if m.get("estado") in ENCENDIDA:
                    maquinas.append(
                        {
                            "nombre": m["nombre"],
                            "prov": prov,
                            "tipo": m.get("tipo", ""),
                            "ritmo": RITMO_MAQUINA.get(m.get("tipo", ""), 9),
                        }
                    )
    nube_ritmo = sum(m["ritmo"] for m in maquinas)
    cola_viva = any(p["tarea"].startswith("Cola de medios") for p in procs)
    ritmo = (local if cola_viva else 0) + nube_ritmo
    quedan = capt[0] + trans + en_nube
    recursos = (["GPU 0", "GPU 1"] if cola_viva else []) + [
        f'{m["nombre"]} ({m["prov"]})' for m in maquinas
    ]
    T.append(
        {
            "id": "atrasado",
            "nombre": "Capturar y transcribir lo atrasado",
            "quedan": round(quedan),
            "unidad": "h de audio",
            "ritmo": round(ritmo, 1),
            "fin": ahora + 3600 * quedan / ritmo if ritmo > 0 else None,
            "recursos": recursos,
            "detalle": f"local {local:.0f} h/h (medido {ventana} h) + nube "
            f"{nube_ritmo:.0f} h/h ({len(maquinas)} "
            f"máquina{'s' if len(maquinas) != 1 else ''}; medido "
            f"{nube_medida:.0f} h/h)",
            "partes": {
                "por capturar": round(capt[0]),
                "por transcribir": round(trans),
                "en la nube": round(en_nube),
            },
        }
    )
    fin = calendario("cola_medios_fin")
    if fin:
        H.append(
            {
                "t": fin,
                "texto": "fin del bucle de la cola de medios "
                f"({time.strftime('%d-%m', time.localtime(fin))})",
            }
        )
    # retranscripción: ritmo en horas de audio con la lista ordenada lista en
    # uso: la de la última línea «Lista: …» del registro (si no, la lista_*.csv
    # más reciente); solo lo posterior a esa línea
    import glob

    log = _leer("data/medios/rehacer/rehacer.log")
    # con dos trabajadores la línea lleva «[tN] » delante
    ls = list(re.finditer(r"^(?:\[t\d+\] )?Lista: (\S+\.csv)", log, re.M))
    lista = (
        ls[-1].group(1)
        if ls
        else (
            sorted(
                glob.glob(os.path.join(RAIZ, "data/medios/rehacer/lista_*.csv"))
                or [""]
            )[-1]
        )
    )
    if ls:
        log = log[ls[-1].end() :]
    marcas = [
        (_ts(a), int(b))
        for a, b in re.findall(
            r"^(?:\[t\d+\] )?(\S+ \S+) \[(\d+)/\d+ ·", log, re.M
        )
    ]
    # total que declara el propio registro
    n_log = max([int(b) for b in re.findall(r"\[\d+/(\d+) ·", log)] or [0])
    marcas = [m for m in marcas if m[0]]
    if os.path.exists(lista) and marcas:
        import csv

        with open(lista, encoding="utf-8") as fh:
            # misma selección que procesos/20_transcribir/rehacer_asr.R: pct >
            # 15 y, si existe la columna, codigo_nuevo = 0, en el orden de la
            # lista
            dur = [
                float(r["duracion_min"] or 0) / 60
                for r in csv.DictReader(fh)
                if float(r["pct"] or 0) > 15
                and (r.get("codigo_nuevo") in (None, "", "0"))
            ]
        # dos trabajadores: la posición más avanzada
        n = max(m[1] for m in marcas)
        viejas = [m for m in marcas if m[0] >= ahora - ventana * 3600] or marcas
        t0, n0 = viejas[0]
        hechas_h = sum(dur[n0 - 1 : n - 1]) if n > n0 else 0
        # trabajadores (etiqueta [tN]): ritmo por hora-trabajador de la ventana
        # × los que corren ahora, para que el segundo trabajador cuente desde
        # que arranca y no se diluya en las 3 h
        tags = {}
        for tg, a in re.findall(
            r"^\[t(\d+)\] (\S+ \S+) \[\d+/\d+ ·", log, re.M
        ):
            tt = _ts(a)
            if tt:
                d_ = tags.setdefault(tg, [tt, tt])
                d_[0] = min(d_[0], tt)
                d_[1] = max(d_[1], tt)
        activos = [k for k, v in tags.items() if v[1] >= ahora - 1200]
        n_trab = max(1, len(activos))
        hw = sum(
            (ahora - max(v[0], ahora - ventana * 3600)) / 3600
            for v in tags.values()
            if v[1] >= ahora - ventana * 3600
        )
        if hw > 0.05 and hechas_h:
            r = hechas_h / hw * n_trab
        else:
            r = (
                hechas_h / ((ahora - t0) / 3600)
                if ahora > t0 and hechas_h
                else 0
            )
        q_h = sum(dur[n - 1 :])
        vivo = any(p["tarea"] == "Retranscripción" for p in procs)
        # terminada: la lista filtrada pierde las filas ya rehechas
        # (codigo_nuevo deja de ser 0) y salía «279 de 0»; si el registro llegó
        # a su último elemento y no queda proceso, está hecha y el total es el
        # del registro
        cerrada = not vivo and rehacer_cerrada()
        if cerrada:
            T.append(
                {
                    "id": "rehacer",
                    "nombre": "Retranscripción (puntuación)",
                    "hecho": True,
                    "quedan": 0,
                    "unidad": "h de audio",
                    "ritmo": 0,
                    "fin": None,
                    "recursos": [],
                    "detalle": "sin piezas útiles: la última pasada acabó "
                    f"con 0 rehechas (la lista trae {len(dur)} filas, "
                    f"{round(q_h)} h brutas, que no se rehacen)",
                }
            )
        elif not vivo and n_log and n >= n_log:
            T.append(
                {
                    "id": "rehacer",
                    "nombre": "Retranscripción (puntuación)",
                    "hecho": True,
                    "quedan": 0,
                    "unidad": "h de audio",
                    "ritmo": 0,
                    "fin": None,
                    "recursos": [],
                    "detalle": f"{n_log} de {n_log} hechas · terminada",
                }
            )
        else:
            T.append(
                {
                    "id": "rehacer",
                    "nombre": "Retranscripción (puntuación)",
                    "quedan": round(q_h),
                    "unidad": "h de audio",
                    "ritmo": round(r, 1),
                    "fin": ahora + 3600 * q_h / r if r > 0 and vivo else None,
                    "recursos": ["GPU libre"] if vivo else [],
                    "detalle": f"{n - 1} de {len(dur)} hechas · {n_trab} "
                    f"trabajador{'es' if n_trab != 1 else ''} por el "
                    "servidor ASR · comparte las GPU locales con la "
                    "cola" + ("" if vivo else " · parada"),
                }
            )
    # pasada de contexto con qwen3:8b: avance y fin previsto desde
    # data/contexto/pasada_*.jsonl (dos mitades, una por GPU)
    try:
        import glob, json as _j

        tot = 0
        for fm in glob.glob(
            os.path.join(RAIZ, "data/contexto/pasada_2026-11-17_g*.meta.json")
        ):
            tot += _j.load(open(fm)).get("total", 0)
        if tot:
            ts_, hechas = [], 0
            for fn in glob.glob(
                os.path.join(RAIZ, "data/contexto/pasada_2026-11-17_g*.jsonl")
            ):
                for ln in _leer(os.path.relpath(fn, RAIZ), 10**9).splitlines():
                    try:
                        x = _j.loads(ln)
                        hechas += 1
                        ts_.append(x["ts"])
                    except Exception:
                        pass
            rec = [t for t in ts_ if t >= ahora - 1800]
            r = (
                len(rec) / max(1, min(1800, ahora - min(rec))) * 3600
                if len(rec) > 5
                else 0
            )
            vivo = any(p["tarea"].startswith("Contexto qwen3") for p in procs)
            quedan = max(0, tot - hechas)
            T.append(
                {
                    "id": "contexto",
                    "nombre": "Contexto de cifras (qwen3:8b)",
                    "quedan": quedan,
                    "unidad": "frases",
                    "ritmo": round(r),
                    "fin": ahora + 3600 * quedan / r
                    if r > 0 and vivo
                    else None,
                    "recursos": ["GPU 0", "GPU 1"] if vivo else [],
                    "hecho": quedan == 0 and not vivo,
                    "detalle": f"{hechas} de {tot} hechas · {r:.0f} "
                    "frases/h (últimos 30 min) · una mitad por GPU, "
                    "solo lectura de la base" + ("" if vivo else " · parada"),
                }
            )
    except Exception:
        pass
    # BORME: días hábiles descargados
    txt = _leer("fuentes/BORME/descarga.log")
    m = re.findall(r"inicio (\d+) días hábiles", txt)
    dias = [
        (_ts(a), b) for a, b in re.findall(r"^(\S+ \S+) día (\d{8})", txt, re.M)
    ]
    if m and dias:
        # los días sin sumario (404: festivos) también cuentan como
        # hechos; con «fin» y sin proceso, terminada
        sin = set(re.findall(r"^\S+ \S+ sin sumario (\d{8})", txt, re.M))
        total, hechos = int(m[-1]), len({d for _, d in dias} | sin)
        viejas = [
            d for d in dias if d[0] and d[0] >= ahora - ventana * 3600
        ] or dias
        r = (
            len(viejas) / max(0.1, (ahora - viejas[0][0]) / 3600)
            if viejas[0][0]
            else 0
        )
        vivo = any(p["tarea"] == "BORME" for p in procs)
        if not vivo and txt.rstrip().endswith("fin"):
            T.append(
                {
                    "id": "borme",
                    "nombre": "Descarga del BORME",
                    "hecho": True,
                    "quedan": 0,
                    "unidad": "días hábiles",
                    "ritmo": 0,
                    "fin": None,
                    "recursos": [],
                    "detalle": f"{hechos} de {total} días ({len(sin)} sin "
                    "sumario) · terminada",
                }
            )
        else:
            T.append(
                {
                    "id": "borme",
                    "nombre": "Descarga del BORME",
                    "quedan": total - hechos,
                    "unidad": "días hábiles",
                    "ritmo": round(r, 1),
                    "fin": ahora + 3600 * (total - hechos) / r
                    if r > 0 and vivo
                    else None,
                    "recursos": ["red (con pausas)"],
                    "detalle": f"{hechos} de {total} días · {r:.0f} días/h",
                }
            )
    # YouTube: bloqueo de 7 días desde el marcador
    yt = os.path.join(RAIZ, "data", "medios", ".yt_bloqueo")
    if os.path.exists(yt):
        fin = os.path.getmtime(yt) + 7 * 86400
        T.append(
            {
                "id": "youtube",
                "nombre": "YouTube en pausa (mítines)",
                "tipo": "bloqueo",
                "fin": fin,
                "recursos": [],
                "detalle": "se respeta el bloqueo; al acabar, " + _regimen_yt(),
            }
        )
        H.append({"t": fin, "texto": "vuelve YouTube"})
    for p in procs:
        if (
            p["tarea"] == "Notas de prensa"
            and p["cpu"] < 1
            and ahora - p["desde"] < 43200
        ):
            H.append(
                {
                    "t": p["desde"] + 43200,
                    "texto": "empieza el piloto de notas de prensa",
                }
            )
    return {
        "trabajos": T,
        "hitos": H,
        "maquinas": maquinas,
        "ritmo_local": round(local, 1),
        "ventana_h": ventana,
    }


def _regimen_yt():
    try:
        return (
            open(
                os.path.join(RAIZ, "data", "medios", "mitines_yt.regimen"),
                encoding="utf-8",
            )
            .read()
            .strip()
            or "a ritmo de reproducción"
        )
    except OSError:
        return "a ritmo de reproducción (~12 h de audio al día)"


def nube():
    n = {"actualizado": time.time()}
    if shutil.which("gcloud"):
        g = {"maquinas": []}
        for l in corre(
            [
                "gcloud",
                "compute",
                "instances",
                "list",
                "--format=value(name,zone.basename(),status,"
                "machineType.basename())",
            ],
            40,
        ).splitlines():
            x = l.split("\t")
            if len(x) >= 3:
                g["maquinas"].append(
                    {
                        "nombre": x[0],
                        "zona": x[1],
                        "estado": x[2],
                        "tipo": x[3] if len(x) > 3 else "",
                    }
                )
        proy = corre(["gcloud", "config", "get-value", "project"]).strip()
        bucket = local("GCS_BUCKET")  # vacío: no se consulta ningún bucket
        if proy and bucket:
            b = f"gs://{bucket}"
            g["pendiente"] = sum(
                1
                for l in corre(
                    ["gcloud", "storage", "ls", f"{b}/pendiente/"], 40
                ).splitlines()
                if not l.endswith("/")
            )
            g["hecho"] = sum(
                1
                for l in corre(
                    ["gcloud", "storage", "ls", f"{b}/hecho/"], 40
                ).splitlines()
                if l.endswith(".json")
            )
        n["google"] = g
    if shutil.which("az"):
        out = corre(
            [
                "az",
                "vm",
                "list",
                "-d",
                "--query",
                "[].{n:name,z:location,e:powerState,t:hardwareProfile.vmSize}",
                "-o",
                "json",
            ],
            60,
        )
        try:
            n["azure"] = {
                "maquinas": [
                    {
                        "nombre": v["n"],
                        "zona": v["z"],
                        "estado": v["e"] or "",
                        "tipo": v["t"],
                    }
                    for v in json.loads(out or "[]")
                ]
            }
        except Exception:
            pass
    # AWS_REGION vacía: no se consulta AWS
    if shutil.which("aws") and AWS_REGION:
        out = corre(
            [
                "aws",
                "ec2",
                "describe-instances",
                "--region",
                AWS_REGION,
                "--query",
                "Reservations[].Instances[].{n:InstanceId,"
                "z:Placement.AvailabilityZone,e:State.Name,"
                "t:InstanceType}",
                "--output",
                "json",
            ],
            60,
        )
        try:
            n["aws"] = {
                "maquinas": [
                    {
                        "nombre": v["n"],
                        "zona": v["z"],
                        "estado": v["e"],
                        "tipo": v["t"],
                    }
                    for v in json.loads(out or "[]")
                ]
            }
        except Exception:
            pass
    return n


MINIPC = {"actualizado": 0, "ok": False, "maquina": {}, "trabajos": []}


def minipc_hilo():
    """Mini PC auxiliar: procesos/90_mantener/minipc/estado.sh por ssh
    (alias minipc), cada 60 s, con timeout corto. Solo lectura."""
    script = os.path.join(
        RAIZ, "procesos", "90_mantener", "minipc", "estado.sh"
    )
    while not os.path.exists(PARAR):
        r = {
            "actualizado": time.time(),
            "ok": False,
            "maquina": {},
            "trabajos": [],
        }
        try:
            out = subprocess.run(
                ["bash", script], capture_output=True, text=True, timeout=25
            ).stdout
            for l in out.splitlines():
                kv = dict(re.findall(r"(\w+)=(\S+)", l))
                if l.startswith("MAQUINA"):
                    r["maquina"], r["ok"] = kv, True
                elif l.startswith("NOTA "):
                    _, i_, t_ = (l.split(" ", 2) + [""])[:3]
                    for j in r["trabajos"]:
                        if j["id"] == i_:
                            j["nota"] = t_[:200]
                elif kv.get("estado"):
                    r["trabajos"].append(
                        {"id": l.split()[0], "colgado": "COLGADO?" in l, **kv}
                    )
        except Exception:
            pass
        # trabajos.csv: qué está hecho (el marcador de estado.sh no
        # siempre existe) y cuándo se recogió
        try:
            with open(
                os.path.join(
                    RAIZ, "procesos", "90_mantener", "minipc", "trabajos.csv"
                ),
                encoding="utf-8",
            ) as fh:
                meta = {x["id"]: x for x in csv.DictReader(fh)}
        except Exception:
            meta = {}
        hoy = time.strftime("%Y-%m-%d")
        for j in r["trabajos"]:
            m = meta.get(j["id"], {})
            j["hecho"] = j.get("estado") == "HECHO" or (
                m.get("estado") or ""
            ).upper().startswith("HECHO")
            j["hoy"] = j["hecho"] and (
                (m.get("recogido") or "").startswith(hoy)
            )
            j["tarea"] = (m.get("tarea") or j["id"])[:60]
        MINIPC.update(r)
        time.sleep(60)


def minipc_efecto(plan_, ahora):
    """Une los trabajos del mini PC al plan. Columnas opcionales de
    procesos/90_mantener/minipc/trabajos.csv: total (ficheros esperados;
    también vale total= en la línea de estado.sh), plan (id de la tarea del
    plan que acelera, p. ej. atrasado) y h_por_fichero (horas de audio por
    fichero, para sumar el ritmo). Sin ellas: «sin efecto»."""
    ef = []
    if not MINIPC.get("ok"):
        return plan_, ef
    meta = {}
    try:
        with open(
            os.path.join(
                RAIZ, "procesos", "90_mantener", "minipc", "trabajos.csv"
            ),
            encoding="utf-8",
        ) as fh:
            meta = {r["id"]: r for r in csv.DictReader(fh)}
    except Exception:
        pass
    plan_ = dict(plan_)
    T = [dict(x) for x in plan_.get("trabajos", [])]
    for j in MINIPC.get("trabajos", []):
        if j.get("estado") != "CORRIENDO":
            continue
        m = meta.get(j["id"], {})
        try:
            total = float(j.get("total") or m.get("total") or 0)
            hechos = float(j.get("hechos") or j.get("ficheros") or 0)
            t0 = time.mktime(
                time.strptime(m.get("lanzado", "")[:16], "%Y-%m-%dT%H:%M")
            )
        except Exception:
            ef.append(
                {
                    "id": j["id"],
                    "texto": "sin efecto en el plan",
                    "tip": "El trabajo no declara total ni fecha de "
                    "lanzamiento (columnas total y lanzado de "
                    "procesos/90_mantener/minipc/trabajos.csv).",
                }
            )
            continue
        r = hechos / max((ahora - t0) / 3600, 0.05)
        fin = (
            ahora + 3600 * (total - hechos) / r
            if total > hechos and r > 0
            else None
        )
        T.append(
            {
                "id": "minipc_" + j["id"],
                "nombre": "Mini PC · " + m.get("tarea", j["id"])[:40],
                "quedan": round(total - hechos),
                "unidad": "peticiones" if j.get("hechos") else "ficheros",
                "ritmo": round(r, 1),
                "fin": fin,
                "recursos": ["mini PC"],
                "detalle": f"{hechos:.0f} de {total:.0f} "
                + ("peticiones" if j.get("hechos") else "ficheros"),
            }
        )
        pid, hpf = m.get("plan", ""), float(m.get("h_por_fichero") or 0)
        x = next((t for t in T if t.get("id") == pid), None)
        if x and hpf > 0 and x.get("ritmo"):
            rc = x["ritmo"] + r * hpf
            fin_c = ahora + 3600 * x["quedan"] / rc
            gana = (x["fin"] - fin_c) / 3600 if x.get("fin") else 0
            x["con_minipc"] = {
                "ritmo": round(rc, 1),
                "fin": fin_c,
                "gana_h": round(gana, 1),
            }
            ef.append(
                {
                    "id": j["id"],
                    "texto": f"adelanta {gana:.1f} h el fin de «{x['nombre']}»"
                    if gana >= 0.1
                    else "sin efecto en el plan",
                    "tip": f"Ritmo combinado {rc:.1f} h/h frente a "
                    f"{x['ritmo']} h/h del PC principal solo.",
                }
            )
        else:
            ef.append(
                {
                    "id": j["id"],
                    "texto": "sin efecto en el plan",
                    "tip": "No acelera ninguna tarea con plan (columnas "
                    "plan y h_por_fichero de trabajos.csv).",
                }
            )
    plan_["trabajos"] = T
    return plan_, ef


# ------------------------------------------- vast.ai (solo lectura)
VAST = {"t": 0, "ok": False, "instancias": [], "credito": None}
VAST_CSV = os.path.join(RAIZ, "data", "vast", "instancias.csv")
VAST_CADA = 240  # con actividad reciente
VAST_CADA_QUIETO = 3600  # sin actividad: como mucho una vez por hora
VAST_LATIDO = os.path.join(RAIZ, "data", "vast", "cola", ".latido")


def vast_activo(ahora=None):
    """Hay actividad en vast: latido del orquestador de menos de 10 min o una
    fila de instancias.csv de las últimas 24 h (solo mira fechas locales)."""
    ahora = ahora or time.time()
    try:
        if ahora - os.path.getmtime(VAST_LATIDO) < 600:
            return True
    except OSError:
        pass
    try:
        ult = 0
        for x in vast_lotes().values():
            ult = max(ult, x.get("fin") or 0, x.get("ini") or 0)
        return ahora - ult < 86400
    except Exception:
        return True


def vast_hilo():
    """Instancias y crédito de vast.ai cada 4 min con actividad reciente y
    cada hora sin ella, solo con el lanzador (la clave sale de .env sin que
    se lea aquí) y con tiempo máximo."""
    while not os.path.exists(PARAR):
        try:
            out = subprocess.run(
                [
                    "bash",
                    os.path.join(
                        RAIZ, "procesos", "20_transcribir", "vast_lanzar.sh"
                    ),
                    "procesos/20_transcribir/vast_ctl.py",
                    "json",
                ],
                capture_output=True,
                text=True,
                timeout=45,
                cwd=RAIZ,
            ).stdout
            d = json.loads(out.strip().splitlines()[-1])
            VAST.update(
                {
                    "t": time.time(),
                    "ok": True,
                    "instancias": d.get("instancias", []),
                    "credito": d.get("credito"),
                }
            )
        except Exception:
            VAST.update({"t": time.time(), "ok": False})
        time.sleep(VAST_CADA if vast_activo() else VAST_CADA_QUIETO)


def vast_lotes():
    """Lotes del registro local: por id, inicio, fin (si se destruyó), dph,
    topes y último estado."""
    L = {}
    try:
        with open(VAST_CSV, encoding="utf-8") as fh:
            for r in csv.DictReader(fh):
                try:
                    t = time.mktime(
                        time.strptime(r["momento"][:19], "%Y-%m-%dT%H:%M:%S")
                    )
                except Exception:
                    continue
                x = L.setdefault(
                    r["id"],
                    {
                        "id": r["id"],
                        "ini": t,
                        "fin": None,
                        "dph": 0.0,
                        "tope_usd": None,
                        "tope_h": None,
                        "estado": "",
                    },
                )
                est = (r.get("estado") or "").strip()
                try:
                    x["dph"] = float(r["dph"]) or x["dph"]
                except Exception:
                    pass
                try:
                    x["tope_usd"] = float(r["tope_usd"])
                    x["tope_h"] = float(r["tope_horas"])
                except Exception:
                    pass
                if est.lower().startswith("creada"):
                    x["ini"] = min(x["ini"], t)
                if est.lower().startswith("destruida"):
                    x["fin"] = t
                x["estado"] = est
    except Exception:
        pass
    return list(L.values())


def vast_resumen(ahora):
    """Máquinas encendidas con minutos y gasto, crédito, alertas «SIGUE
    ENCENDIDA» y gasto USD del mes / total (estimado: dph × duración)."""
    vivas = {str(i["id"]): i for i in VAST["instancias"]}
    maq = []
    for i in VAST["instancias"]:
        dur = max(0, ahora - (i.get("start_date") or ahora))
        dph = i.get("dph_total") or 0
        maq.append(
            {
                "id": i["id"],
                "gpu": f'{i.get("num_gpus") or 1}x {i.get("gpu_name") or "?"}',
                "estado": i.get("actual_status") or "",
                "dph": dph,
                "min": round(dur / 60),
                "gasto": dph * dur / 3600,
                "lugar": i.get("geolocation") or "",
                "disco": i.get("disk_space"),
            }
        )
    mes = time.strftime("%Y-%m", time.localtime(ahora))
    um = ut = 0.0
    medido = bool(VAST["instancias"]) and all(
        i.get("total_cost") is not None for i in VAST["instancias"]
    )
    lotes = vast_lotes()
    for x in lotes:
        v = vivas.get(x["id"])
        if v:
            dur = ahora - (v.get("start_date") or x["ini"])
            dph = v.get("dph_total") or x["dph"]
            c = (
                v["total_cost"]
                if v.get("total_cost") is not None
                else dph * dur / 3600
            )
        else:
            # sin «destruida»: hasta el tope de horas del lote
            fin = x["fin"] or (
                x["ini"] + (x["tope_h"] or 1) * 3600 if VAST["ok"] else ahora
            )
            c = x["dph"] * max(0, min(fin, ahora) - x["ini"]) / 3600
        ut += c
        um += (
            c if time.strftime("%Y-%m", time.localtime(x["ini"])) == mes else 0
        )
    # «SIGUE ENCENDIDA» del registro solo cuenta si la API la sigue listando (si
    # no, ya se destruyó)
    alerta = [
        x["id"]
        for x in lotes
        if "SIGUE ENCENDIDA" in x["estado"].upper()
        and (not VAST["ok"] or str(x["id"]) in vivas)
    ]
    return {
        "ok": VAST["ok"],
        "t": VAST["t"],
        "maquinas": maq,
        "credito": VAST["credito"],
        "alerta": alerta,
        "lotes": len(lotes),
        "mes_usd": um,
        "total_usd": ut,
        "tipo": "medido" if medido and maq else "estimado",
    }


def revisados():
    """Ids de trabajos del mini PC con error ya revisado
    (data/medios/monitor_revisados.txt: «id  # motivo»); no avisan."""
    try:
        with open(
            os.path.join(RAIZ, "data", "medios", "monitor_revisados.txt"),
            encoding="utf-8",
        ) as fh:
            return {
                l.split("#")[0].strip() for l in fh if l.split("#")[0].strip()
            }
    except OSError:
        return set()


def esperas(cl, disco_libre):
    """Lo intencionado o sin trabajo («en espera», no alerta). Cada entrada
    dice la causa real y si hace falta actuar."""
    E = []
    cl = cl or {}
    real = sum((cl.get("por_transcribir") or {}).values()) + sum(
        (cl.get("por_capturar") or {}).values()
    )
    for b in cl.get("bloqueado") or []:
        E.append(
            {
                "texto": f"Bloqueado: {b['motivo']} · {b['n']} piezas",
                "tip": b["tip"]
                + " No hace falta actuar salvo que quieras desbloquearlo.",
            }
        )
    mp = MINIPC if MINIPC.get("ok") else {}
    for j in mp.get("trabajos", []):
        if j.get("estado") == "ERROR" and j.get("id") not in revisados():
            nota = j.get("nota") or "sin nota en el trabajo"
            E.append(
                {
                    "texto": f"Mini PC · {j['id']}: terminó con error, sin "
                    "tarea abierta",
                    "tip": f"Causa: {nota}. Si el resto salió bien no hace "
                    "falta actuar; reintentar solo si interesa lo "
                    "excluido.",
                }
            )
    if disco_libre is not None and disco_libre < 80:
        E.append(
            {
                "texto": f"Disco / bajo: {disco_libre} GB libres (la cola "
                "se para a 50)",
                "tip": "Causa: audios descargados y salidas en fuentes/. "
                "Actuar: liberar audio ya transcrito y recogido antes "
                "de llegar a 50 GB.",
                "actuar": True,
            }
        )
    return E


def avisos(cl=None, disco_libre=None):
    a = []
    yt = os.path.join(RAIZ, "data", "medios", ".yt_bloqueo")
    if os.path.exists(yt):
        a.append(
            {
                "tipo": "espera",
                "texto": "YouTube en pausa (marcador .yt_bloqueo del "
                + time.strftime(
                    "%d-%m %H:%M", time.localtime(os.path.getmtime(yt))
                )
                + "); la cola corre sin_yt",
                "tip": "Bloqueo de protección: se levanta solo; no hace "
                "falta actuar.",
            }
        )
    for f, t in (
        (
            "procesos/20_transcribir/nube/PARAR",
            "Nube: orden de parar puesta (a propósito)",
        ),
        (
            "procesos/PARAR_REHACER",
            "Retranscripción: orden de parar puesta (a propósito)",
        ),
    ):
        if os.path.exists(os.path.join(RAIZ, f)):
            a.append(
                {
                    "tipo": "espera",
                    "texto": t,
                    "tip": f"Marcador {f}: se quita borrándolo.",
                }
            )
    for e in esperas(cl, disco_libre):
        a.append({"tipo": "espera", **e})
    # vigía de cargas (procesos/90_mantener/vigia.py, cron cada 10 min): alertas
    # activas, compactas (máx. 3 y «+N»)
    try:
        with open(
            os.path.join(RAIZ, "data", "vigia.json"), encoding="utf-8"
        ) as fh:
            v = json.load(fh)
        if time.time() - v.get("generado", 0) > 30 * 60:
            a.append(
                {
                    "tipo": "vigia",
                    "texto": "Vigía sin actualizarse hace más de 30 min "
                    "(cron o marcador PARAR_VIGIA)",
                }
            )
        else:
            al = [
                x
                for x in v.get("alertas", [])
                if x.get("nivel") != "info"
                or time.time() - x.get("desde", 0) < 3600
            ]
            for x in al[:3]:
                a.append(
                    {
                        "tipo": "vigia",
                        "texto": "Vigía: " + x["texto"],
                        "tip": x.get("orden", ""),
                    }
                )
            if len(al) > 3:
                a.append(
                    {
                        "tipo": "vigia",
                        "texto": f"Vigía: y {len(al) - 3} alertas más "
                        "(data/vigia.json)",
                    }
                )
            for x in v.get("espera", []):
                a.append(
                    {
                        "tipo": "espera",
                        "texto": x["texto"],
                        "tip": x.get("tip", ""),
                    }
                )
    except Exception:
        pass
    return a


class Servir(BaseHTTPRequestHandler):
    def do_GET(self):
        if self.headers.get("Host", "") not in HOSTS_OK:  # DNS rebinding
            self.send_error(403)
            return
        ruta = self.path.split("?")[0]
        # la interfaz: solo la sirve el monitor; la web
        # pública no la lleva
        if ruta == "/monitor.js":
            try:
                cuerpo = open(
                    os.path.join(
                        os.path.dirname(os.path.realpath(__file__)),
                        "monitor_ui.js",
                    ),
                    "rb",
                ).read()
            except OSError:
                self.send_error(404)
                return
            self.send_response(200)
            self.send_header("Content-Type", "text/javascript; charset=utf-8")
            self.send_header("Cache-Control", "no-store")
            self.send_header("Content-Length", str(len(cuerpo)))
            self.end_headers()
            self.wfile.write(cuerpo)
            return
        if ruta not in (
            "/monitor.json",
            "/historial.json",
            "/historial_largo.json",
        ):
            self.send_error(404)
            return
        cuerpo = (
            ESTADO["hist"]
            if ruta == "/historial.json"
            else largo_json()
            if ruta == "/historial_largo.json"
            else ESTADO["json"]
        )
        self.send_response(200)
        self.send_header("Content-Type", "application/json; charset=utf-8")
        self.send_header("Cache-Control", "no-store")
        # solo la web local (WEB_PUERTO del mismo equipo) puede leerlo desde el
        # navegador
        org = self.headers.get("Origin", "")
        if re.fullmatch(
            r"http://(%s):%s"
            % ("|".join(map(re.escape, IPS + ["localhost"])), WEB_PUERTO),
            org,
        ):
            self.send_header("Access-Control-Allow-Origin", org)
        self.send_header("Content-Length", str(len(cuerpo)))
        self.end_headers()
        self.wfile.write(cuerpo)

    def log_message(self, *a):
        pass


def hist_relleno(con):
    """Al arrancar: ritmo por hora de las últimas 6 h con la base, para no
    empezar vacío."""
    P = []
    if con is None:
        return P
    try:
        ahora = time.time()
        for k in range(HIST_HORAS, 0, -1):
            a, b = f"-{k} hours", f"-{k - 1} hours"
            f = lambda c, t: f"strftime('%Y-%m-%dT%H:%M:%SZ', 'now', '{t}')"
            loc = con.execute(f"""SELECT coalesce(sum(t.duracion_s), 0) / 3600.0
                                  FROM transcripcion t
                                  WHERE t.creado_en >= {f(0, a)}
                                  AND t.creado_en < {f(0, b)}
                  AND NOT EXISTS (SELECT 1 FROM nube_lote n
                  WHERE n.fuente_id = t.fuente_id)""").fetchone()[0]
            nb = con.execute(
                "SELECT coalesce(sum(duracion_s), 0) / 3600.0 FROM "
                f"nube_lote WHERE recogido_en >= {f(0, a)} AND "
                f"recogido_en < {f(0, b)}"
            ).fetchone()[0]
            P.append(
                {
                    "t": ahora - (k - 0.5) * 3600,
                    "rl": round(loc, 1),
                    "rn": round(nb, 1),
                    "base": 1,
                }
            )
    except Exception:
        pass
    return P


def hist_muestra(ahora, g, e, plan_, maq):
    fin = {
        x["id"]: x.get("fin")
        for x in plan_.get("trabajos", [])
        if x.get("id") in ("atrasado", "rehacer")
    }
    nom = sum(m["ritmo"] for m in plan_.get("maquinas", []))
    m = {
        "t": round(ahora),
        "cpu": round(e["cpu"]),
        "mp": MINIPC["maquina"].get("cpu", "").rstrip("%")
        if MINIPC.get("ok")
        else None,
        "maq": maq,
        "rl": plan_.get("ritmo_local"),
        "rn": nom,
        "fa": round(fin["atrasado"]) if fin.get("atrasado") else None,
        "fr": round(fin["rehacer"]) if fin.get("rehacer") else None,
    }
    for x in g:
        m[f"g{x['i']}"] = round(x["uso"])
        m[f"m{x['i']}"] = round(x["mem"] / 1024, 1)
    return m


# ---------------------------------------------------------------- costes
# Resumen en euros del mes y del acumulado, cada cifra «medido» o «estimado».
# Tarifas y fijos editables en modelo/costes/. Solo órdenes de consulta de
# costes; nunca credenciales.
COSTES_ESTADO = os.path.join(RAIZ, "data", "medios", "costes_estado.json")
COSTES_CACHE = os.path.join(RAIZ, "data", "medios", "costes_cache.json")
# último valor leído: {"mes": EUR, "total": EUR, "t": ts}
NUBE_COSTE = {"aws": None, "azure": None}


def tarifas():
    import csv

    t = {}
    try:
        with open(
            os.path.join(RAIZ, "modelo", "costes", "tarifas.csv"),
            encoding="utf-8",
        ) as fh:
            for r in csv.DictReader(fh):
                t[r["clave"]] = r["valor"]
    except Exception:
        pass
    return t


def _f(t, k, d):
    try:
        return float(t.get(k, d))
    except Exception:
        return d


def fijos_eur(hoy):
    """Fijos de modelo/costes/fijos.csv: (mes, acumulado, filas válidas).
    Cada fila: €/mes × % del proyecto (vacío = 100)."""
    import csv

    mes = tot = 0.0
    n = 0
    try:
        with open(
            os.path.join(RAIZ, "modelo", "costes", "fijos.csv"),
            encoding="utf-8",
        ) as fh:
            for r in csv.DictReader(
                l for l in fh if not l.lstrip().startswith("#")
            ):
                try:
                    e = float(r["eur_mes"]) * (
                        float(r.get("porcentaje_proyecto") or 100) / 100
                    )
                    d = time.strptime(r["desde"], "%Y-%m-%d")
                except Exception:
                    continue
                n += 1
                meses = (
                    (hoy.tm_year - d.tm_year) * 12 + hoy.tm_mon - d.tm_mon + 1
                )
                if meses >= 1:
                    mes += e
                    tot += e * meses
    except Exception:
        pass
    return mes, tot, n


_HU = {"t": 0, "v": {}}


def horas_usuario():
    """Horas de trabajo por mes: marcas de tiempo de los mensajes en las
    sesiones de Claude Code de este proyecto (carpeta CLAUDE_SESIONES; vacía
    = no se calculan; solo el campo timestamp; sesiones activas = huecos <
    30 min) más horas manuales opcionales. No se lee ningún contenido."""
    if time.time() - _HU["t"] < 300:
        return _HU["v"]
    import glob, csv, datetime

    ts = []
    for f in (
        glob.glob(os.path.join(os.path.expanduser(CLAUDE_SESIONES), "*.jsonl"))
        if CLAUDE_SESIONES
        else []
    ):
        try:
            with open(f, encoding="utf-8", errors="replace") as fh:
                for l in fh:
                    if (
                        '"type":"user"' not in l.replace(" ", "")
                        or "tool_result" in l
                        or "toolUseResult" in l
                    ):
                        continue
                    try:
                        j = json.loads(l)
                        if (
                            j.get("type") == "user"
                            and not j.get("isSidechain")
                            and j.get("timestamp")
                        ):
                            ts.append(
                                datetime.datetime.fromisoformat(
                                    j["timestamp"].replace("Z", "+00:00")
                                ).timestamp()
                            )
                    except Exception:
                        pass
        except Exception:
            pass
    ts.sort()
    v = {}
    for a, b in zip(ts, ts[1:]):
        if b - a < 1800:
            m = time.strftime("%Y-%m", time.localtime(a))
            v[m] = v.get(m, 0) + (b - a) / 3600
    try:
        with open(
            os.path.join(RAIZ, "modelo", "costes", "horas_manuales.csv"),
            encoding="utf-8",
        ) as fh:
            for r in csv.DictReader(
                l for l in fh if not l.lstrip().startswith("#")
            ):
                try:
                    m = r["fecha"][:7]
                    v[m] = v.get(m, 0) + float(r["horas"])
                except Exception:
                    pass
    except Exception:
        pass
    _HU["t"], _HU["v"] = time.time(), v
    return v


def previo_gpu(con, st, tar):
    """Horas de GPU anteriores al monitor, por mes: transcripciones locales
    (fuera de nube_lote) ÷ ritmo medio por GPU (estimado)."""
    desde = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime(st["desde"]))
    r = _f(tar, "gpu_ritmo_h_por_h", 12) or 12
    out = {}
    try:
        for m, h in con.execute(
            """SELECT substr(t.creado_en, 1, 7), sum(t.duracion_s) / 3600.0
                FROM transcripcion t WHERE t.creado_en < ?
                AND NOT EXISTS (SELECT 1 FROM nube_lote n
                WHERE n.fuente_id = t.fuente_id) GROUP BY 1""",
            (desde,),
        ):
            out[m] = h / r
    except Exception:
        pass
    return out


def costes_cargar():
    try:
        with open(COSTES_ESTADO, encoding="utf-8") as fh:
            return json.load(fh)
    except Exception:
        return None


def costes_estado_inicial(con, tar):
    """Primera vez: horas de máquina en la nube anteriores al monitor,
    estimadas con el audio recogido (audio/ritmo nominal)."""
    st = {"desde": time.time(), "kwh": {}, "maq_h": {}, "previo_h": {}}
    try:
        for mes, h in con.execute(
            "SELECT substr(recogido_en, 1, 7), sum(duracion_s) / 3600.0 "
            "FROM nube_lote WHERE recogido_en IS NOT NULL GROUP BY 1"
        ):
            st["previo_h"][mes] = round(h / RITMO_MAQUINA["g2-standard-8"], 1)
    except Exception:
        pass
    return st


def costes_acumular(st, dt, g, maquinas, mes):
    """Suma vatios·tiempo (solo GPU trabajando + base del PC mientras
    trabajan), horas de GPU y de máquinas en la nube, por mes."""
    tar = tarifas()
    ocup = [x for x in g if x["uso"] > 50]
    w = sum(x.get("w") or 0 for x in ocup) + (
        _f(tar, "base_pc_w", 90) if ocup else 0
    )
    st["kwh"][mes] = st["kwh"].get(mes, 0) + w * dt / 3.6e6
    for x in ocup:
        st["wsum"] = st.get("wsum", 0) + (x.get("w") or 0) * dt
        st["wdt"] = st.get("wdt", 0) + dt
        d = st.setdefault("gpu_h", {}).setdefault(mes, {})
        d[str(x["i"])] = d.get(str(x["i"]), 0) + dt / 3600
    if ocup:
        st.setdefault("pc_h", {})[mes] = (
            st.get("pc_h", {}).get(mes, 0) + dt / 3600
        )
    for m in maquinas:
        k = f'{m["prov"]}:{m.get("tipo", "")}'
        d = st["maq_h"].setdefault(mes, {})
        d[k] = d.get(k, 0) + dt / 3600
    st["w"] = round(w)


def costes_nube_hilo():
    """AWS (como mucho 1 vez al día, 0,01 USD por llamada) y Azure (cada
    hora), en segundo plano y con caché."""
    cache = {}
    try:
        with open(COSTES_CACHE, encoding="utf-8") as fh:
            cache = json.load(fh)
    except Exception:
        pass
    hoy = time.strftime("%Y-%m-%d")
    mes0 = hoy[:7]
    while not os.path.exists(PARAR):
        ahora = time.time()
        tar = tarifas()
        eur = _f(tar, "usd_eur", 0.92)
        if (
            shutil.which("aws")
            and AWS_REGION
            and ahora - cache.get("aws", {}).get("t", 0) > 86400
        ):
            try:
                out = corre(
                    [
                        "aws",
                        "ce",
                        "get-cost-and-usage",
                        "--time-period",
                        "Start=2026-01-01,"
                        f"End={time.strftime('%Y-%m-%d', time.localtime(ahora + 86400))}",
                        "--granularity",
                        "MONTHLY",
                        "--metrics",
                        "UnblendedCost",
                        "--output",
                        "json",
                    ],
                    60,
                )
                r = json.loads(out)["ResultsByTime"]
                m = {
                    x["TimePeriod"]["Start"][:7]: float(
                        x["Total"]["UnblendedCost"]["Amount"]
                    )
                    * eur
                    for x in r
                }
                cache["aws"] = {"t": ahora, "meses": m, "ok": True}
            except Exception:
                # reintenta en 6 h
                cache["aws"] = {
                    "t": ahora - 86400 + 6 * 3600,
                    "meses": {},
                    "ok": False,
                }
        if (
            shutil.which("az")
            and ahora - cache.get("azure", {}).get("t", 0) > 3600
        ):
            try:
                out = corre(
                    [
                        "az",
                        "consumption",
                        "usage",
                        "list",
                        "--start-date",
                        "2026-01-01",
                        "--end-date",
                        time.strftime("%Y-%m-%d"),
                        "--query",
                        "[].{d:usageStart,c:pretaxCost,m:currency}",
                        "-o",
                        "json",
                    ],
                    120,
                )
                m = {}
                for x in json.loads(out):
                    k = (x.get("d") or "")[:7]
                    v = float(x.get("c") or 0) * (
                        eur if x.get("m") == "USD" else 1
                    )
                    m[k] = m.get(k, 0) + v
                cache["azure"] = {"t": ahora, "meses": m, "ok": True}
            except Exception:
                cache["azure"] = {
                    "t": ahora - 3600 + 1200,
                    "meses": {},
                    "ok": False,
                }
        try:
            with open(COSTES_CACHE, "w", encoding="utf-8") as fh:
                json.dump(cache, fh)
        except Exception:
            pass
        for k in ("aws", "azure"):
            NUBE_COSTE[k] = cache.get(k)
        time.sleep(120)


API_DIR = os.path.join(RAIZ, "data", "api")
_API_CACHE = {}  # ruta -> (mtime, size, USD)


def api_anthropic():
    """Gasto de la API de Anthropic (USD), una fuente por ejecución, sin
    contar nada dos veces. Solo local, sin red. Medido: (1) campo «coste»
    (en la raíz o en r) de cada jsonl de data/api, salvo las cachés
    (duplican los resultados);
    (2) gasto_*.json del corpus (en lugar de clasificar_cache.jsonl) y
        consultas/*.json (coste_usd);
    (3) si lanzador.log tiene «TOTAL x USD → ruta» de esa ejecución, manda
        ese total sobre la suma del jsonl;
    (4) modelo/costes/api_ajustes.csv: pérdidas sin registro (fecha,
        concepto, usd, fuente).
    Estimado aparte: lotes enviados del corpus sin recoger (*.id sin
    *.hecho), al precio medio de gasto_*.json. Devuelve {"medido":
    [(concepto, usd, mes)], "estimado": [(concepto, usd)]}."""
    import glob

    med = []
    tot_log = {}
    try:
        with open(
            os.path.join(API_DIR, "lanzador.log"),
            encoding="utf-8",
            errors="replace",
        ) as fh:
            for ln in fh:
                m = re.match(r"TOTAL ([0-9.]+) USD.*?→ (\S+)", ln)
                if m:
                    tot_log[
                        os.path.normpath(os.path.join(RAIZ, m.group(2)))
                    ] = float(m.group(1))
    except Exception:
        pass
    for f in glob.glob(os.path.join(API_DIR, "**", "*.jsonl"), recursive=True):
        b = os.path.basename(f)
        if b.endswith("_cache.jsonl"):
            continue
        try:
            stt = os.stat(f)
            k = (stt.st_mtime, stt.st_size)
            if _API_CACHE.get(f, (None,))[0] != k:
                u = 0.0
                with open(f, encoding="utf-8", errors="replace") as fh:
                    for ln in fh:
                        try:
                            d = json.loads(ln)
                            r = d.get("r")
                            u += float(
                                d.get("coste")
                                or (
                                    r.get("coste") if isinstance(r, dict) else 0
                                )
                                or 0
                            )
                        except Exception:
                            pass
                _API_CACHE[f] = (k, u)
            u = tot_log.get(os.path.normpath(f), _API_CACHE[f][1])
            if u:
                med.append(
                    (
                        os.path.relpath(f, API_DIR),
                        u,
                        time.strftime("%Y-%m", time.localtime(stt.st_mtime)),
                    )
                )
        except Exception:
            pass
    precio = []
    for f in (
        glob.glob(os.path.join(API_DIR, "**", "gasto_*.json"), recursive=True)
        + glob.glob(os.path.join(API_DIR, "consultas", "*.json"))
        + [
            g
            for g in glob.glob(
                os.path.join(API_DIR, "**", "diseno_respuesta*.json"),
                recursive=True,
            )
            if "consultas" not in g and "fallido" not in g
        ]
    ):
        try:
            d = json.load(open(f, encoding="utf-8"))
            u = float(d.get("usd", d.get("coste_usd", 0)) or 0)
            if u:
                med.append(
                    (
                        os.path.relpath(f, API_DIR),
                        u,
                        time.strftime(
                            "%Y-%m", time.localtime(os.stat(f).st_mtime)
                        ),
                    )
                )
                if os.path.basename(f).startswith("gasto_"):
                    # gasto_<tramo>.json es el ACUMULADO del tramo,
                    # no el precio de un lote: se divide por los lotes recogidos
                    tramo = os.path.basename(f)[6:-5]
                    n = len(
                        glob.glob(
                            os.path.join(
                                os.path.dirname(f), "corpus", tramo + "_*.hecho"
                            )
                        )
                        + glob.glob(
                            os.path.join(os.path.dirname(f), tramo + "_*.hecho")
                        )
                    )
                    if n:
                        precio.append(u / n)
        except Exception:
            pass
    try:
        with open(
            os.path.join(RAIZ, "modelo", "costes", "api_ajustes.csv"),
            encoding="utf-8",
        ) as fh:
            for r in csv.DictReader(fh):
                med.append(
                    (
                        "ajuste: " + r["concepto"][:60],
                        float(r["usd"]),
                        (r.get("fecha") or "")[:7],
                    )
                )
    except Exception:
        pass
    est = []
    p1 = sum(precio) / len(precio) if precio else 0
    for f in glob.glob(
        os.path.join(API_DIR, "**", "corpus", "*.id"), recursive=True
    ):
        if not os.path.exists(f[:-3] + ".hecho") and p1:
            est.append((os.path.basename(f)[:-3] + " (lote en vuelo)", p1))
    return {"medido": med, "estimado": est}


def api_credito():
    try:
        with open(
            os.path.join(RAIZ, "modelo", "costes", "creditos.csv"),
            encoding="utf-8",
        ) as fh:
            for r in csv.DictReader(fh):
                if r.get("clave") == "api_anthropic_credito_usd":
                    return float(r["valor"])
    except Exception:
        pass
    return None


def costes(con, st, ahora, estado_maq=()):
    tar = tarifas()
    hoy = time.localtime(ahora)
    mes = time.strftime("%Y-%m", hoy)
    dias_mes = {
        1: 31,
        2: 29 if hoy.tm_year % 4 == 0 else 28,
        3: 31,
        4: 30,
        5: 31,
        6: 30,
        7: 31,
        8: 31,
        9: 30,
        10: 31,
        11: 30,
        12: 31,
    }[hoy.tm_mon]
    transc = (hoy.tm_mday - 1) + hoy.tm_hour / 24 + hoy.tm_min / 1440 or 0.01
    eur = _f(tar, "usd_eur", 0.92)
    items = []
    # X: gasto real anotado en consulta_api (R/x_api.R)
    try:
        xm = con.execute(
            "SELECT coalesce(sum(coste_usd), 0) FROM consulta_api WHERE red "
            "= 'x' AND hecha_en >= ?",
            (mes + "-01",),
        ).fetchone()[0]
        xt = con.execute(
            "SELECT coalesce(sum(coste_usd), 0) FROM consulta_api WHERE red "
            "= 'x'"
        ).fetchone()[0]
        items.append(
            {
                "id": "x",
                "nombre": "X API",
                "mes": xm * eur,
                "total": xt * eur,
                "tipo": "medido",
                "grupo": "fijos",
                "proy": max(xm, _f(tar, "x_cuota_usd", 22)) * eur,
                "pn": "cuota fija: el mayor entre lo gastado y la cuota "
                "mensual de X",
                "nota": f"{xm:.2f} de {_f(tar, 'x_cuota_usd', 22):.0f} USD "
                "del mes (anotado en consulta_api)",
            }
        )
    except Exception:
        items.append(
            {
                "id": "x",
                "nombre": "X API",
                "mes": None,
                "total": None,
                "tipo": "sin dato",
                "grupo": "fijos",
                "nota": "base ocupada",
            }
        )
    # API de Anthropic: suma local de los archivos de data/api (sin red)
    try:
        ap = api_anthropic()
        um = ut = 0.0
        porp = {}
        for c, u, m in ap["medido"]:
            ut += u
            um += u if m == mes else 0
            pr = c.split("/")[0] if "/" in c else c
            porp[pr] = porp.get(pr, 0) + u
        ue = sum(u for _, u in ap["estimado"])
        cr = api_credito()
        det = (
            f"Medido {ut:.2f} USD (mes {um:.2f}) + estimado {ue:.2f} USD de "
            f"{len(ap['estimado'])} lotes en vuelo. Por prueba: "
            + ", ".join(
                f"{k} {v:.2f}"
                for k, v in sorted(porp.items(), key=lambda x: -x[1])[:14]
            )
            + " USD"
        )
        if cr:
            det += (
                f". Quedan {max(cr - ut - ue, 0):.2f} de {cr:.0f} USD "
                "concedidos"
            )
        gd = _f(tar, "api_goteo_usd_dia", 0.33) * max(0, dias_mes - transc)
        items.append(
            {
                "id": "api_anthropic",
                "nombre": "API Anthropic",
                "mes": um * eur,
                "total": ut * eur,
                "tipo": "medido",
                "proy": (um + gd) * eur,
                "pn": f"lo ya gastado ({um:.2f} USD, no se extrapola) + "
                f"goteo {_f(tar, 'api_goteo_usd_dia', 0.33):.2f} "
                f"USD/día × {max(0, dias_mes - transc):.0f} días "
                "restantes; los lotes en vuelo van en su fila",
                "nota": det
                + " (jsonl con coste, TOTAL del lanzador, consultas y "
                "modelo/costes/api_ajustes.csv; USD→EUR de tarifas.csv)",
            }
        )
        if ue:
            items.append(
                {
                    "id": "api_anthropic_est",
                    "nombre": "API Anthropic (lotes en vuelo)",
                    "mes": ue * eur,
                    "total": ue * eur,
                    "tipo": "estimado",
                    "proy": ue * eur,
                    "pn": "lotes ya enviados: se pagan una vez, sin extrapolar",
                    "nota": ", ".join(f"{c} {u:.2f}" for c, u in ap["estimado"])
                    + " USD (precio medio de gasto_*.json; se mide al "
                    "recogerlos)",
                }
            )
    except Exception:
        pass

    # Google: horas de máquina × tarifa (estimado)
    def horas(prov):
        mm = tt = 0.0
        for m, d in st["maq_h"].items():
            for k, h in d.items():
                if k.startswith(prov + ":"):
                    c = (
                        _f(
                            tar,
                            k.replace("google:", "gcloud:")
                            if prov == "google"
                            else k,
                            0,
                        )
                        * h
                    )
                    tt += c
                    mm += c if m == mes else 0
        return mm, tt

    ph = _f(tar, "proy_nube_horas", 24)

    def nube_extra(prov):
        """Máquinas encendidas ahora × horas previstas × tarifa (EUR)."""
        c = 0.0
        for m in estado_maq:
            if m.get("prov") == prov:
                k = f'{prov}:{m.get("tipo", "")}'
                c += (
                    _f(
                        tar,
                        k.replace("google:", "gcloud:")
                        if prov == "google"
                        else k,
                        0,
                    )
                    * ph
                )
        return c

    gm, gt = horas("google")
    previo = st.get("previo_h", {})
    pt = sum(previo.values()) * _f(tar, "gcloud:g2-standard-8", 0.30)
    pm = previo.get(mes, 0) * _f(tar, "gcloud:g2-standard-8", 0.30)
    alm = _f(tar, "gcloud_almacenamiento_mes", 0)
    items.append(
        {
            "id": "google",
            "nombre": "Google Cloud",
            "mes": gm + pm + alm,
            "total": gt + pt + alm,
            "tipo": "estimado",
            "proy": gm + pm + alm + nube_extra("google"),
            "pn": f"gastado + máquinas encendidas ahora × {ph:g} h "
            "previstas × tarifa; no se extrapolan los arranques "
            "pasados",
            "nota": "horas de máquina × tarifa (modelo/costes/tarifas.csv); "
            "antes del monitor, por audio recogido",
        }
    )
    for prov, nombre in (("aws", "AWS"), ("azure", "Azure")):
        c = NUBE_COSTE.get(prov)
        if c and c.get("ok"):
            items.append(
                {
                    "id": prov,
                    "nombre": nombre,
                    "mes": c["meses"].get(mes, 0),
                    "total": sum(c["meses"].values()),
                    "tipo": "medido",
                    "proy": c["meses"].get(mes, 0) + nube_extra(prov),
                    "pn": f"facturado + máquinas encendidas ahora × {ph:g} "
                    "h previstas × tarifa",
                    "nota": "facturación del proveedor, consultada "
                    + time.strftime("%H:%M", time.localtime(c["t"])),
                }
            )
        else:
            mm, tt = horas(prov)
            items.append(
                {
                    "id": prov,
                    "nombre": nombre,
                    "mes": mm,
                    "total": tt,
                    "tipo": "sin dato" if not (mm or tt) else "estimado",
                    "proy": mm + nube_extra(prov),
                    "pn": f"gastado + máquinas encendidas ahora × {ph:g} h "
                    "previstas × tarifa",
                    "nota": "sin máquinas"
                    if not (mm or tt)
                    else "horas de máquina × tarifa; la factura no se pudo "
                    "leer",
                }
            )
    # vast.ai: lotes del registro local (dph × duración); medido solo si la API
    # da el gasto real
    try:
        vr = vast_resumen(ahora)
        if vr["lotes"] or vr["maquinas"]:
            cr = (
                f". Crédito {vr['credito']:.2f} USD"
                if vr.get("credito") is not None
                else ""
            )
            items.append(
                {
                    "id": "vast",
                    "nombre": "vast.ai",
                    "mes": vr["mes_usd"] * eur,
                    "total": vr["total_usd"] * eur,
                    "tipo": vr["tipo"],
                    "proy": (
                        vr["mes_usd"]
                        + sum(
                            m["dph"]
                            for m in vr["maquinas"]
                            if re.search("running", m["estado"] or "", re.I)
                        )
                        * ph
                    )
                    * eur,
                    "pn": f"gastado + instancias en marcha × {ph:g} h "
                    "previstas × $/h; los arranques pasados no se "
                    "extrapolan",
                    "nota": f"{vr['lotes']} lote(s) de "
                    "data/vast/instancias.csv: $/h × duración entre "
                    "«creada» y «destruida» (en marcha: hasta ahora); "
                    f"{vr['mes_usd']:.2f} USD este mes{cr}",
                }
            )
    except Exception:
        pass
    # Electricidad: monitor (medida) + desde el inicio del proyecto
    # (reconstruida con las transcripciones locales)
    base, pk = _f(tar, "base_pc_w", 90), _f(tar, "kwh_eur", 0.15)
    w_gpu = (
        st["wsum"] / st["wdt"]
        if st.get("wdt", 0) > 600
        else _f(tar, "gpu_w_trabajando", 150)
    )
    previo = previo_gpu(con, st, tar)
    kwh_m = (
        st["kwh"].get(mes, 0) + previo.get(mes, 0) * (w_gpu + base / 2) / 1000
    )
    kwh_t = (
        sum(st["kwh"].values())
        + sum(previo.values()) * (w_gpu + base / 2) / 1000
    )
    inicio = tar.get("inicio_proyecto", "")
    items.append(
        {
            "id": "luz",
            "nombre": "Electricidad",
            "mes": kwh_m * pk,
            "total": kwh_t * pk,
            "tipo": "estimado",
            "grupo": "variables",
            "proy": kwh_m * pk * dias_mes / transc,
            "pn": "consumo continuo: ritmo medido del mes extrapolado a los "
            "días del mes",
            "nota": f"desde {inicio}: {kwh_t:.0f} kWh ({kwh_m:.0f} este "
            f"mes) a {pk:.2f} €/kWh. Horas de GPU = audio local ÷ "
            f"{_f(tar, 'gpu_ritmo_h_por_h', 12):.0f} h/h por GPU; "
            f"{w_gpu:.0f} W por GPU trabajando + {base:.0f} W de base solo "
            "mientras trabajan. Monitor midiendo desde "
            f"{time.strftime('%Y-%m-%d', time.localtime(st['desde']))}",
        }
    )
    fm, ft, nf = fijos_eur(hoy)
    items.append(
        {
            "id": "fijos",
            "nombre": "Claude y fijos",
            "mes": fm if nf else None,
            "total": ft if nf else None,
            "tipo": "estimado" if nf else "sin dato",
            "grupo": "fijos",
            "proy": fm if nf else None,
            "pn": "cuota mensual de fijos.csv: el importe del mes",
            "nota": "modelo/costes/fijos.csv: €/mes × % del proyecto"
            if nf
            else "modelo/costes/fijos.csv sin filas: añade el plan de "
            "Claude (importe, desde, porcentaje_proyecto)",
        }
    )
    # Imputados: tiempo propio y amortización
    hu = horas_usuario()
    hum, hut = hu.get(mes, 0), sum(hu.values())
    # Tu tiempo: solo horas inferidas (parciales: se trabaja en paralelo en
    # otras cosas); no se multiplica por tarifa ni suma (criterio fijo)
    items.append(
        {
            "id": "tiempo",
            "nombre": "Tu tiempo",
            "mes": None,
            "total": None,
            "tipo": "horas",
            "grupo": "horas",
            "horas": [round(hum, 1), round(hut, 1)],
            "nota": f"{hum:.0f} h este mes · {hut:.0f} h en total, "
            "inferidas de tus mensajes en Claude Code (huecos < 30 "
            "min) y horas_manuales.csv; parciales: trabajas en "
            "paralelo en otras cosas",
        }
    )
    ahora_h = lambda m: (
        (ahora - time.mktime(time.strptime(m + "-01", "%Y-%m-%d"))) / 3600
    )

    def amort(nombre, pre, gpu_i):
        try:
            precio = float(tar.get(pre + "_precio_eur", ""))
            vida = float(tar.get(pre + "_vida_anios", ""))
            comp = tar.get(pre + "_compra", "")
            time.strptime(comp, "%Y-%m-%d")
        except Exception:
            return None
        mens = precio / (vida * 12)
        tm = tt = 0.0
        for m in sorted(set(list(previo) + list(st.get("pc_h", {})))):
            if m < comp[:7] or m < inicio[:7]:
                continue
            if gpu_i is None:
                hh = st.get("pc_h", {}).get(m, 0) + previo.get(m, 0) / 2
            else:
                hh = (
                    st.get("gpu_h", {}).get(m, {}).get(str(gpu_i), 0)
                    + previo.get(m, 0) / 2
                )
            per = ahora_h(m) if m == mes else 730
            c = mens * min(1, hh / per)
            tt += c
            tm += c if m == mes else 0
        return (
            tm,
            tt,
            mens,
            f"{precio:.0f} € / {vida:g} años = {mens:.1f} €/mes × (horas de "
            "trabajo del proyecto ÷ horas del periodo)",
        )

    # Una sola fila «Amortización PC»: PC (RAM, placa, discos, CPU, periféricos)
    # + GPU 0 + GPU 1; el desglose va en la nota
    partes, falta = [], []
    for nombre, pre, gi in (
        ("PC (sin GPU)", "pc", None),
        ("GPU 0", "gpu0", 0),
        ("GPU 1", "gpu1", 1),
    ):
        r = amort(nombre, pre, gi)
        (partes.append((nombre, r)) if r else falta.append(pre))
    if partes:
        tm_ = sum(r[0] for _, r in partes)
        tt_ = sum(r[1] for _, r in partes)
        cuota = sum(r[2] for _, r in partes)
        desg = " | ".join(
            f"{n}: {r[0]:.2f} € este mes ({r[3]})" for n, r in partes
        )
        items.append(
            {
                "id": "am_pc",
                "nombre": "Amortización PC",
                "mes": tm_,
                "total": tt_,
                "tipo": "estimado",
                "grupo": "fijos",
                "proy": min(cuota, tm_ * dias_mes / transc),
                "pn": "reparto de una cuota mensual: ritmo del mes "
                "extrapolado, con tope en la cuota",
                "nota": "Desglose: "
                + desg
                + (f"; faltan datos de {', '.join(falta)}" if falta else "")
                + ". Componentes del PC (RAM, placa, discos, CPU, fuente, "
                "caja) en la nota de pc_precio_eur de "
                "modelo/costes/tarifas.csv",
            }
        )
    else:
        items.append(
            {
                "id": "am_pc",
                "nombre": "Amortización PC",
                "mes": None,
                "total": None,
                "tipo": "sin dato",
                "grupo": "fijos",
                "nota": "faltan pc_precio_eur, pc_compra y pc_vida_anios en "
                "tarifas.csv",
            }
        )
    for i in items:
        i.setdefault("grupo", "variables")
        i.setdefault("proy", i["mes"])
        i.setdefault("pn", "valor del mes, sin extrapolar")
    faltan = []
    if not nf:
        faltan.append("fijos.csv (plan de Claude)")
    faltan += [
        i["nombre"]
        for i in items
        if i["id"] == "am_pc" and i["tipo"] == "sin dato"
    ]
    suma = lambda g, k: sum(i[k] or 0 for i in items if i["grupo"] == g)
    fij_m, fij_t = suma("fijos", "mes"), suma("fijos", "total")
    var_m, var_t = suma("variables", "mes"), suma("variables", "total")
    proy_f, proy_v = suma("fijos", "proy"), suma("variables", "proy")
    proy = proy_f + proy_v
    try:
        h = con.execute(
            "SELECT coalesce(sum(duracion_s), 0) / 3600.0 FROM "
            "transcripcion WHERE creado_en >= ?",
            (mes + "-01",),
        ).fetchone()[0]
    except Exception:
        h = 0
    return {
        "mes": mes,
        "items": items,
        "fijos_mes": fij_m,
        "fijos_total": fij_t,
        "var_mes": var_m,
        "var_total": var_t,
        "proy_fijos": proy_f,
        "proy_var": proy_v,
        "mes_total": fij_m + var_m,
        "total": fij_t + var_t,
        "faltan": faltan,
        "desde": inicio,
        "proy": proy,
        "h_audio_mes": round(h),
        "eur_h": var_m / h if h > 50 else None,
    }


# ------------------------------------------------ historial largo (días)
LARGO = os.path.join(RAIZ, "data", "medios", "monitor_historial.jsonl")
LARGO_VIVO, RECON = [], []
DECISIONES = os.path.join(RAIZ, "modelo", "monitor", "eventos.csv")


def largo_cargar():
    try:
        with open(LARGO, encoding="utf-8") as fh:
            for l in fh:
                try:
                    LARGO_VIVO.append(json.loads(l))
                except Exception:
                    pass
    except Exception:
        pass


def largo_anotar(ahora, plan_, maq):
    """Cada 10 min, en disco (sobrevive a reinicios): fin previsto, lo que
    queda y ritmos."""
    a = next(
        (x for x in plan_.get("trabajos", []) if x.get("id") == "atrasado"), {}
    )
    r = next(
        (x for x in plan_.get("trabajos", []) if x.get("id") == "rehacer"), {}
    )
    m = {
        "t": round(ahora),
        "fa": round(a["fin"]) if a.get("fin") else None,
        "fr": round(r["fin"]) if r.get("fin") else None,
        "q": a.get("quedan"),
        "qr": r.get("quedan"),
        "rl": plan_.get("ritmo_local"),
        "rn": sum(x["ritmo"] for x in plan_.get("maquinas", [])),
        "maq": maq,
    }
    LARGO_VIVO.append(m)
    try:
        with open(LARGO, "a", encoding="utf-8") as fh:
            fh.write(json.dumps(m) + "\n")
    except Exception:
        pass


def reconstruir(inicio_iso, paso_h=3, ventana_h=6):
    """Hacia atrás desde el inicio del proyecto, con la base: lo que quedaba
    en cada instante (piezas descubiertas sin transcribir, con su duración)
    y el ritmo de las `ventana_h` horas anteriores (todas las
    transcripciones, locales y de la nube). Fin = t + quedaba / ritmo. Sin
    ritmo, sin punto."""
    import bisect, calendar

    P = []
    try:
        con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True, timeout=5)
        media = (
            con.execute(
                "SELECT avg(duracion_s) FROM pieza WHERE duracion_s > 0"
            ).fetchone()[0]
            or 3600
        )
        iso = lambda x: (
            calendar.timegm(time.strptime(x[:19], "%Y-%m-%dT%H:%M:%S"))
            if x
            else None
        )
        tr = {}
        for fid, c in con.execute(
            "SELECT fuente_id, min(creado_en) FROM transcripcion GROUP BY 1"
        ):
            tr[fid] = iso(c)
        piezas = []
        for d, dur, fid in con.execute(
            """SELECT descubierto_en, coalesce(duracion_s, ?), fuente_id
                FROM pieza WHERE tipo_pieza IS NOT NULL
                AND url NOT LIKE '%youtu%'
                AND (estado = 'capturar' OR fuente_id IS NOT NULL)
                AND descubierto_en IS NOT NULL""",
            (media,),
        ):
            piezas.append((iso(d), dur / 3600, tr.get(fid)))
        tt = sorted(
            (iso(c), d / 3600)
            for c, d in con.execute(
                "SELECT creado_en, duracion_s FROM transcripcion WHERE "
                "creado_en IS NOT NULL"
            )
        )
        con.close()
        xs, acum = [x[0] for x in tt], [0]
        for _, h in tt:
            acum.append(acum[-1] + h)
        t0 = calendar.timegm(time.strptime(inicio_iso, "%Y-%m-%d"))
        t1 = time.time()
        t = t0 + 86400  # el primer día no hay ritmo medible
        while t < t1:
            q = sum(
                h for d, h, tr_ in piezas if d <= t and (tr_ is None or tr_ > t)
            )
            a, b = (
                bisect.bisect_left(xs, t - ventana_h * 3600),
                bisect.bisect_right(xs, t),
            )
            r = (acum[b] - acum[a]) / ventana_h
            P.append(
                {
                    "t": round(t),
                    "q": round(q),
                    "r": round(r, 1),
                    "fa": round(t + 3600 * q / r) if r > 1 else None,
                }
            )
            t += paso_h * 3600
    except Exception as e:
        print("reconstruir:", e, flush=True)
    RECON[:] = P


def largo_json():
    import csv, calendar

    dec = []
    try:
        with open(DECISIONES, encoding="utf-8") as fh:
            for r in csv.DictReader(
                l for l in fh if not l.lstrip().startswith("#")
            ):
                f = (r.get("fecha_hora") or "").strip()
                try:
                    t = (
                        calendar.timegm(time.strptime(f, "%Y-%m-%d %H:%M"))
                        if " " in f
                        else calendar.timegm(time.strptime(f, "%Y-%m-%d"))
                        + 43200
                    )
                    # horas de pared locales, no UTC
                    t = (
                        time.mktime(time.strptime(f, "%Y-%m-%d %H:%M"))
                        if " " in f
                        else time.mktime(time.strptime(f, "%Y-%m-%d")) + 43200
                    )
                except Exception:
                    continue
                dec.append(
                    {
                        "t": t,
                        "texto": r.get("etiqueta") or r.get("texto", ""),
                        "tipo": (r.get("tipo") or "local").strip(),
                        "hora": " " in f,
                    }
                )
    except Exception:
        pass
    return json.dumps(
        {
            "reconstruido": RECON,
            "vivo": LARGO_VIVO,
            "decisiones": sorted(dec, key=lambda x: x["t"]),
            "inicio": tarifas().get("inicio_proyecto", ""),
        },
        ensure_ascii=False,
    ).encode("utf-8")


def main():
    with open(os.path.join(RAIZ, "data", "medios", "monitor.pid"), "w") as fh:
        fh.write(str(os.getpid()))
    for ip in IPS:
        try:
            srv = ThreadingHTTPServer((ip, PUERTO), Servir)
            threading.Thread(target=srv.serve_forever, daemon=True).start()
        except OSError as e:
            print(f"no se pudo escuchar en {ip}:{PUERTO}: {e}", flush=True)
    cst = costes_cargar()
    if cst is None:
        try:
            c1 = sqlite3.connect(f"file:{DB}?mode=ro", uri=True, timeout=2)
            cst = costes_estado_inicial(c1, tarifas())
            c1.close()
        except Exception:
            cst = {"desde": time.time(), "kwh": {}, "maq_h": {}, "previo_h": {}}
    threading.Thread(target=costes_nube_hilo, daemon=True).start()
    threading.Thread(target=minipc_hilo, daemon=True).start()
    threading.Thread(target=vast_hilo, daemon=True).start()
    largo_cargar()
    t_largo = 0
    threading.Thread(
        target=reconstruir,
        args=(tarifas().get("inicio_proyecto", "2026-10-28"),),
        daemon=True,
    ).start()
    t_prev, t_cost, estado_costes = time.time(), 0, {}
    psutil.cpu_percent(None)
    escanear(0)
    estado_nube, t_nube, estado_colas, t_db, estado_plan, n_maq, t_hist = (
        {},
        0,
        {},
        0,
        {},
        -1,
        0,
    )
    try:
        c0 = sqlite3.connect(f"file:{DB}?mode=ro", uri=True, timeout=2)
        HIST.extend(hist_relleno(c0))
        c0.close()
    except Exception:
        pass
    while not os.path.exists(PARAR):
        ahora = time.time()
        try:
            con = sqlite3.connect(f"file:{DB}?mode=ro", uri=True, timeout=2)
        except Exception:
            con = None
        if ahora - t_nube > NUBE_CADA:
            estado_nube, t_nube = nube(), ahora
        g, pid_gpu = gpus()
        try:
            procs = procesos(pid_gpu, con)
        # un proceso que muere a media lectura no debe tumbar el
        # monitor
        except Exception as e:
            print(f"procesos: {e!r}", flush=True)
            procs = []
        try:
            gpu_nombres(g, pid_gpu)
        except Exception as e:
            print(f"gpu_nombres: {e!r}", flush=True)
        maq = sum(
            1
            for x in estado_nube.values()
            if isinstance(x, dict)
            for m in x.get("maquinas", [])
            if m.get("estado") in ENCENDIDA
        )
        # una máquina nueva recalcula el plan al momento
        if ahora - t_db > DB_CADA or maq != n_maq:
            estado_colas, estado_plan, t_db, n_maq = (
                colas(con),
                plan(con, estado_nube, procs),
                ahora,
                maq,
            )
        vis, efectos = minipc_efecto(estado_plan, ahora)
        dt = min(10, ahora - t_prev)
        t_prev = ahora
        mes_c = time.strftime("%Y-%m", time.localtime(ahora))
        costes_acumular(cst, dt, g, estado_plan.get("maquinas", []), mes_c)
        if ahora - t_cost > 30 and con is not None:
            estado_costes, t_cost = (
                costes(con, cst, ahora, estado_plan.get("maquinas", [])),
                ahora,
            )
            try:
                with open(COSTES_ESTADO + ".tmp", "w", encoding="utf-8") as fh:
                    json.dump(cst, fh)
                os.replace(COSTES_ESTADO + ".tmp", COSTES_ESTADO)
            except Exception:
                pass
        vm, du = psutil.virtual_memory(), shutil.disk_usage(RAIZ)
        datos = {
            "generado": ahora,
            "equipo": {
                "cpu": psutil.cpu_percent(None),
                "nucleos": psutil.cpu_count(),
                "carga": os.getloadavg()[0],
                "ram": round(vm.used / 2**30, 1),
                "ram_total": round(vm.total / 2**30),
                "disco_libre": round(du.free / 2**30),
                "disco_total": round(du.total / 2**30),
            },
            "gpus": g,
            "procesos": procs,
            "cpu_top": cpu_top(),
            "asr": asr_servidores(con),
            "plan": vis,
            "colas": estado_colas,
            "nube": estado_nube,
            "registros": {k: ultima_linea(v) for k, v in LOGS.items()},
            "avisos": avisos(estado_colas, round(du.free / 2**30)),
            "costes": estado_costes,
            "vast": vast_resumen(ahora),
            "minipc": {
                **MINIPC,
                "trabajos": [
                    {**j, "revisado": j.get("id") in revisados()}
                    for j in MINIPC.get("trabajos", [])
                ],
                "efecto": efectos
                or [
                    {
                        "id": "",
                        "texto": "sin efecto en el plan",
                        "tip": "Ningún trabajo del mini PC está corriendo "
                        "ahora.",
                    }
                ],
            },
        }
        if con is not None:
            con.close()
        if ahora - t_hist >= HIST_CADA and estado_plan:
            t_hist = ahora
            HIST.append(
                hist_muestra(ahora, g, datos["equipo"], estado_plan, maq)
            )
            while HIST and HIST[0]["t"] < ahora - HIST_HORAS * 3600:
                HIST.pop(0)
            ESTADO["hist"] = json.dumps(HIST, default=list).encode("utf-8")
        if (
            ahora - t_largo >= 600
            and estado_plan
            and estado_plan.get("trabajos")
        ):
            t_largo = ahora
            largo_anotar(ahora, estado_plan, maq)
        ESTADO["json"] = json.dumps(
            datos, ensure_ascii=False, default=list
        ).encode("utf-8")
        time.sleep(3)


if __name__ == "__main__":
    main()
