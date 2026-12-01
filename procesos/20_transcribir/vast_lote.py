"""Lote en vast.ai: alquila la GPU mínima, transcribe y separa voces, trae los
JSON y DESTRUYE la máquina.

Autor: asistente:claude (2026-11-11). Solo mediante el lanzador:
    procesos/20_transcribir/vast_lanzar.sh procesos/20_transcribir/vast_lote.py
        --tope-usd 0.30 --tope-horas 1 AUDIO [AUDIO ...]
    procesos/20_transcribir/vast_lanzar.sh procesos/20_transcribir/vast_lote.py
        --buscar     (solo lista ofertas; sin gasto)
Opciones: --max-dph 0.35 ($/h máximo de la oferta) · --salida
data/vast/salidas · --paso 0.2. También es módulo: vast_rehacer.py importa de
aquí en_eee(), la imagen, la instalación y el ssh.

Seguridad:
- Se destruye la instancia SIEMPRE al acabar (finally), también ante error o
  Ctrl+C, y se comprueba.
- Tope de gasto y de horas obligatorios: si se alcanzan, se corta y se destruye.
- Cada instancia se apunta en data/vast/instancias.csv (id, creada, tope) para
  procesos/20_transcribir/vast_vigilante.py.
- A la máquina solo van audio público, el código de
  procesos/20_transcribir/transcribir.py y procesos/20_transcribir/diarizar.py y
  los pesos de
pyannote (fuentes/MODELOS/). Nunca la clave de vast, .env, tokens ni la base.
- SSH con la clave propia ~/.ssh/vast_realidad (la usa ssh; no se lee), con -F
  /dev/null, IdentitiesOnly, sin reenvío de
agente ni X11 y known_hosts propio por instancia (data/vast/ssh/); ssh y scp sin
la clave de vast en el entorno. Mismos parámetros que en local y en Google
(procesos/20_transcribir/nube/arranque.sh): torch 2.11 cu128, faster-whisper
1.2.1, pyannote.audio 4.0.7. El resultado es candidato, como todo lo transcrito.
"""

import argparse, csv, datetime, json, os, shlex, subprocess, sys, time
import urllib.error, urllib.request

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
BASE = "https://console.vast.ai/api"
UA = "realidad-proyecto/0.1 (investigacion)"
# clave SSH propia para vast.ai: VAST_SSH_KEY en procesos/local.env.sh
# (2026-11-25)
sys.path.insert(0, os.path.join(RAIZ, "procesos"))
from local_env import local  # noqa: E402

CLAVE_SSH = os.path.expanduser(local("VAST_SSH_KEY", "~/.ssh/vast_realidad"))
MODELO_PYANNOTE = os.path.join(
    RAIZ,
    "fuentes",
    "MODELOS",
    "models--pyannote--speaker-diarization-community-1",
)
REGISTRO = os.path.join(RAIZ, "data", "vast", "instancias.csv")
ETIQUETA = "realidad-lote"
# Imagen: etiqueta concreta, la que resolvía @vastai-automatic-tag (probada el
# 2026-11-11), no un digest: vast puede rehacerla con el mismo nombre. Si la
# retira o cambia, poner la nueva tras probarla.
IMAGEN = "vastai/pytorch:cuda-12.4.1-auto"
KNOWN = os.path.join(RAIZ, "data", "vast", "ssh")
INSTALAR = r"""set -e
touch ~/.no_auto_tmux
command -v ffmpeg >/dev/null || (apt-get update -qq && DEBIAN_FRONTEND=noninteractive apt-get install -y -qq ffmpeg)
if [ ! -f /opt/t/.ok ]; then   # marca al final: si se cortó a medias, se repite entero (2026-11-11)
  rm -rf /opt/t; python3 -m venv /opt/t
  /opt/t/bin/pip install -q --upgrade pip
  /opt/t/bin/pip install -q torch==2.11.0 torchaudio==2.11.0 --index-url https://download.pytorch.org/whl/cu128
  # versiones fijadas = las del .venv local (2026-11-11)
  /opt/t/bin/pip install -q faster-whisper==1.2.1 ctranslate2==4.8.4 pyannote.audio==4.0.7 av==15.1.0 nvidia-cublas-cu12==12.8.4.1 nvidia-cudnn-cu12==9.19.0.56
  touch /opt/t/.ok
fi
mkdir -p /w/py /w/audio /w/sal ~/.cache/huggingface/hub
HF_HUB_DISABLE_TELEMETRY=1 /opt/t/bin/python -c "from faster_whisper.utils import download_model; download_model('large-v3-turbo')" >/dev/null 2>&1
/opt/t/bin/python -c "import torch; assert torch.cuda.is_available(); print('torch', torch.__version__, torch.cuda.get_device_name(0))"
"""
ENTORNO = (
    'SP=$(/opt/t/bin/python -c "import '
    'site;print(site.getsitepackages()[0])"); '
    'export '
    'LD_LIBRARY_PATH=$SP/nvidia/cublas/lib:$SP/nvidia/cudnn/lib:${LD_LIBRARY_PATH:-} '
    'HF_HUB_OFFLINE=1 HF_HUB_DISABLE_TELEMETRY=1; cd /w; '
)


def log(*a):
    print(datetime.datetime.now().strftime("%H:%M:%S"), *a, flush=True)


def api(metodo, ruta, cuerpo=None):
    k = os.environ.get("VAST_AI_API_KEY")
    if not k:
        sys.exit(
            "Falta VAST_AI_API_KEY: lanza con "
            "procesos/20_transcribir/vast_lanzar.sh"
        )
    datos = json.dumps(cuerpo).encode() if cuerpo is not None else None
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
    except urllib.error.HTTPError as e:
        raise RuntimeError(
            f"HTTP {e.code} en {ruta}: "
            f"{e.read()[:300].decode(errors='replace')}"
        )
    return json.loads(t) if t.strip() else {}


# Solo anfitriones del Espacio Económico Europeo (2026-11-15) (el audio lleva
# voces de oyentes; arts. 28 y 44-46 RGPD). País = código final de
# «geolocation».
EEE = {
    "AT",
    "BE",
    "BG",
    "HR",
    "CY",
    "CZ",
    "DK",
    "EE",
    "FI",
    "FR",
    "DE",
    "GR",
    "HU",
    "IE",
    "IT",
    "LV",
    "LT",
    "LU",
    "MT",
    "NL",
    "PL",
    "PT",
    "RO",
    "SK",
    "SI",
    "ES",
    "SE",
    "IS",
    "LI",
    "NO",
}


def en_eee(o):
    g = str(o.get("geolocation") or "").strip().upper()
    return g[-2:] in EEE and (len(g) == 2 or not g[-3].isalpha())


def buscar(max_dph, n=40):
    q = {
        "limit": n,
        "type": "ondemand",
        "verified": {"eq": True},
        "rentable": {"eq": True},
        "gpu_ram": {"gte": 16000},
        "reliability": {"gte": 0.995},
        "cuda_max_good": {"gte": 12.4},
        "disk_space": {"gte": 30},
        "dph_total": {"lte": max_dph},
        "cpu_cores_effective": {"gte": 8},
        "inet_down": {"gte": 200},
        "order": [["dph_total", "asc"]],
    }
    return [
        o for o in api("POST", "/v0/bundles/", q).get("offers", []) if en_eee(o)
    ]


def instancia(i):
    for x in api("GET", "/v1/instances/").get("instances", []):
        if x.get("id") == i:
            return x
    return None


def ssh_destino(x):
    p = (x.get("ports") or {}).get("22/tcp")
    if p and x.get("public_ipaddr"):
        return x["public_ipaddr"].strip(), str(p[0]["HostPort"])
    if x.get("ssh_host") and x.get("ssh_port"):
        return x["ssh_host"], str(x["ssh_port"])
    return None


def sin_clave():
    """Entorno para subprocesos (ssh, scp, R, Python local) sin la clave de
    vast."""
    e = dict(os.environ)
    e.pop("VAST_AI_API_KEY", None)
    return e


def opciones_ssh(inst=None):
    """Opciones comunes de ssh/scp (revisión de seguridad, 2026-11-11): sin
    configuración del usuario, solo esta clave, sin reenvío de agente ni X11
    y un known_hosts propio por instancia."""
    os.makedirs(KNOWN, exist_ok=True)
    return [
        "-F",
        "/dev/null",
        "-i",
        CLAVE_SSH,
        "-o",
        "IdentitiesOnly=yes",
        "-o",
        "ForwardAgent=no",
        "-o",
        "ForwardX11=no",
        "-o",
        "BatchMode=yes",
        "-o",
        "StrictHostKeyChecking=accept-new",
        "-o",
        f"UserKnownHostsFile={os.path.join(KNOWN, f'known_{inst or 'x'}')}",
        "-o",
        "ConnectTimeout=20",
        "-o",
        "ServerAliveInterval=30",
        "-o",
        "ServerAliveCountMax=6",
    ]


def ssh(dest, orden, tiempo=3600, inst=None):
    h, p = dest
    return subprocess.run(
        ["ssh", "-p", p] + opciones_ssh(inst) + [f"root@{h}", orden],
        capture_output=True,
        text=True,
        timeout=tiempo,
        env=sin_clave(),
    )


def scp(dest, origen, destino, subir=True, carpeta=False, inst=None):
    h, p = dest
    a = (
        ["scp", "-q", "-P", p]
        + opciones_ssh(inst)
        + (["-r"] if carpeta else [])
    )
    a += (
        [origen, f"root@{h}:{destino}"]
        if subir
        else [f"root@{h}:{origen}", destino]
    )
    subprocess.run(a, check=True, timeout=3600, env=sin_clave())


def orden_autodestruccion(segundos):
    """Orden remota: tras `segundos`, la máquina se destruye a sí misma con
    la clave de instancia que vast pone dentro (CONTAINER_API_KEY, limitada
    a esa instancia; no es la nuestra) y, si eso falla, para el contenedor
    (kill 1)."""
    guion = (
        f"sleep {int(segundos)}; "
        "K=$(tr '\\0' '\\n' < /proc/1/environ | sed -n "
        "'s/^CONTAINER_API_KEY=//p'); "
        "I=$(tr '\\0' '\\n' < /proc/1/environ | sed -n 's/^CONTAINER_ID=//p'); "
        "[ -n \"$K\" ] && [ -n \"$I\" ] && curl -s -m 30 -X DELETE -H "
        "\"Authorization: Bearer $K\" "
        "\"https://console.vast.ai/api/v0/instances/$I/\" > "
        "/root/.autodestruccion 2>&1; "
        "sleep 90; kill -TERM 1; poweroff -f"
    )
    return (
        f"setsid nohup bash -c {shlex.quote(guion)} > /dev/null 2>&1 < "
        "/dev/null & echo armado"
    )


def arrancar_vigilante(ociosa_min=20):
    """Vigilante en su propia sesión (2026-11-25, revisión de seguridad):
    destruye la instancia si pasa su tope (data/vast/instancias.csv) aunque
    este proceso muera. Si ya hay uno en marcha, no lanza otro."""
    try:
        if os.path.exists(
            f"/proc/{int(open(os.path.join(RAIZ, 'data', 'vast', 'vigilante.pid')).read().strip())}"
        ):
            return
    except (OSError, ValueError):
        pass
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
            str(ociosa_min),
        ],
        stdin=subprocess.DEVNULL,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
        start_new_session=True,
        cwd=RAIZ,
        env=os.environ.copy(),
    )
    log("vigilante arrancado (data/vast/vigilante.log)")


def apuntar(i, dph, tope_usd, tope_h, estado):
    os.makedirs(os.path.dirname(REGISTRO), exist_ok=True)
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
                estado,
            ]
        )


def main():
    ap = argparse.ArgumentParser(allow_abbrev=False)
    ap.add_argument("audios", nargs="*")
    ap.add_argument("--buscar", action="store_true")
    ap.add_argument("--tope-usd", type=float)
    ap.add_argument("--tope-horas", type=float)
    ap.add_argument("--max-dph", type=float, default=0.35)
    ap.add_argument(
        "--salida", default=os.path.join(RAIZ, "data", "vast", "salidas")
    )
    ap.add_argument("--paso", type=float, default=None)
    a = ap.parse_args()

    ofertas = buscar(a.max_dph)
    for o in ofertas[:8]:
        log(
            f"oferta {o['id']} · {o.get('num_gpus', 1)}x "
            f"{o.get('gpu_name')} "
            f"{round((o.get('gpu_ram') or 0) / 1024)} GB · "
            f"{o.get('dph_total', 0):.3f} $/h · fiab "
            f"{o.get('reliability', 0):.4f} · "
            f"{o.get('cpu_cores_effective', 0):.0f} CPU · "
            f"{o.get('inet_down', 0):.0f} Mb/s · {o.get('geolocation')}"
        )
    if a.buscar:
        return
    # mismos máximos que procesos/20_transcribir/vast_lanzar.sh, por si se llama
    # sin él (2026-11-25)
    if (a.tope_usd or 0) > 8 or (a.tope_horas or 0) > 12:
        sys.exit("tope fuera de los máximos (8 $, 12 h)")
    if a.tope_usd is None or a.tope_horas is None:
        sys.exit("Faltan --tope-usd y --tope-horas.")
    if not a.audios:
        sys.exit("Faltan audios.")
    if not os.path.isdir(MODELO_PYANNOTE):
        sys.exit(f"Falta el modelo de pyannote en {MODELO_PYANNOTE}")
    if not ofertas:
        sys.exit(f"Sin ofertas por debajo de {a.max_dph} $/h.")
    o = ofertas[0]
    dph = o["dph_total"]
    if dph * a.tope_horas > a.tope_usd * 1.0001:
        log(
            f"aviso: {dph:.3f} $/h × {a.tope_horas} h supera el tope de "
            f"{a.tope_usd} $; manda el tope en $"
        )
    t0 = time.time()
    # dph se corrige con el de la instancia al arrancar
    gastado = lambda: dph * (time.time() - t0) / 3600

    def vigilar():
        if gastado() > a.tope_usd or (time.time() - t0) / 3600 > a.tope_horas:
            raise RuntimeError(
                f"tope alcanzado ({gastado():.3f} $, "
                f"{(time.time() - t0) / 60:.0f} min)"
            )

    r = api(
        "PUT",
        f"/v0/asks/{o['id']}/",
        {
            "image": IMAGEN,
            "disk": 30,
            "runtype": "ssh_direct",
            "label": ETIQUETA,
            "target_state": "running",
            "cancel_unavail": True,
        },
    )
    i = r.get("new_contract")
    if not i:
        sys.exit(f"No se creó la instancia: {r}")
    log(
        f"instancia {i} creada · {o.get('gpu_name')} · {dph:.3f} $/h · tope "
        f"{a.tope_usd} $ / {a.tope_horas} h"
    )
    apuntar(i, dph, a.tope_usd, a.tope_horas, "creada")
    arrancar_vigilante()
    hechos = 0
    try:
        dest = None
        while True:  # esperar a que arranque y acepte SSH
            vigilar()
            x = instancia(i)
            # el $/h real de la instancia incluye el disco: es
            # mayor que el de la oferta
            if x and x.get("dph_total"):
                dph = max(dph, x["dph_total"])
            if x and x.get("actual_status") == "running" and ssh_destino(x):
                dest = ssh_destino(x)
                if ssh(dest, "true", 60, i).returncode == 0:
                    break
            if time.time() - t0 > 900:
                raise RuntimeError("no arrancó en 15 min")
            time.sleep(15)
        # autodestrucción por si este ordenador se cae: tope de horas + 30 min
        # desde el arranque
        resto = max(600, (a.tope_horas + 0.5) * 3600 - (time.time() - t0))
        s = ssh(dest, orden_autodestruccion(resto), 60, i)
        log(
            f"autodestrucción armada en {resto / 3600:.1f} h: "
            f"{(s.stdout or s.stderr).strip()[-100:]}"
        )
        log(f"arrancada en {(time.time() - t0) / 60:.1f} min · instalando")
        s = ssh(dest, INSTALAR, 1800, i)
        if s.returncode:
            raise RuntimeError("instalación: " + (s.stderr or s.stdout)[-800:])
        log((s.stdout.strip().splitlines() or [""])[-1])
        for f in ("transcribir.py", "diarizar.py"):
            scp(
                dest,
                os.path.join(RAIZ, "procesos", "20_transcribir", f),
                "/w/py/",
                inst=i,
            )
        scp(
            dest,
            MODELO_PYANNOTE,
            "/root/.cache/huggingface/hub/",
            carpeta=True,
            inst=i,
        )
        log(f"listo en {(time.time() - t0) / 60:.1f} min · {gastado():.3f} $")
        os.makedirs(a.salida, exist_ok=True)
        for au in a.audios:
            vigilar()
            nom = os.path.basename(au)
            base = nom.split(".")[0]
            scp(dest, au, f"/w/audio/{nom}", inst=i)
            t1 = time.time()
            paso = f" --paso {a.paso}" if a.paso else ""
            q = shlex.quote
            s = ssh(
                dest,
                ENTORNO + "/opt/t/bin/python -I py/transcribir.py "
                f"{q('audio/' + nom)} {q('sal/' + base + '.json')} "
                "--modelo large-v3-turbo --idioma es > "
                f"{q('sal/' + base + '.log')} 2>&1 && "
                f"/opt/t/bin/python -I py/diarizar.py {q('audio/' + nom)} "
                f"{q('sal/' + base + '.json')} "
                f"{q('sal/' + base + '.voces.json')}{paso} >> "
                f"{q('sal/' + base + '.log')} 2>&1; echo $?",
                7200,
                i,
            )
            if s.stdout.strip().splitlines()[-1:] != ["0"]:
                t = ssh(
                    dest,
                    f"tail -c 1500 {shlex.quote('/w/sal/' + base + '.log')}",
                    60,
                    i,
                ).stdout
                raise RuntimeError(f"{nom}: falló · {t}")
            for ext in (".json", ".voces.json"):
                scp(
                    dest,
                    f"/w/sal/{base}{ext}",
                    os.path.join(a.salida, f"{base}.vast{ext}"),
                    subir=False,
                    inst=i,
                )
            hechos += 1
            log(
                f"{nom}: {time.time() - t1:.0f} s (transcribir + voces) · "
                f"{gastado():.3f} $"
            )
    finally:
        try:
            api("DELETE", f"/v0/instances/{i}/")
            for _ in range(12):
                time.sleep(5)
                if instancia(i) is None:
                    break
            sigue = instancia(i) is not None
        except Exception as e:
            sigue = True
            log(f"error al destruir: {e}")
        apuntar(
            i,
            dph,
            a.tope_usd,
            a.tope_horas,
            "SIGUE ENCENDIDA" if sigue else "destruida",
        )
        log(
            (
                "¡ATENCIÓN! la instancia sigue: destrúyela en la web · "
                if sigue
                else "instancia destruida · "
            )
            + f"{hechos}/{len(a.audios)} audios · "
            f"{(time.time() - t0) / 60:.1f} min · ~{gastado():.3f} $"
        )


if __name__ == "__main__":
    main()
