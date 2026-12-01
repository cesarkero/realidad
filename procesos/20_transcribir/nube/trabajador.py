"""Trabajador de transcripción en la nube (2026-11-09; v2 con reserva atómica).

Uso (en la máquina):  python -I trabajador.py gs://BUCKET K N

Toma audios de gs://BUCKET/pendiente/ uno a uno. Para que dos trabajadores (de
esta máquina o de otra) no cojan el mismo, antes de empezar crea
gs://BUCKET/reserva/<audio> con la condición «solo si no existe»
(--if-generation-match=0): Cloud Storage garantiza que solo uno lo consigue.
Para cada audio:
1. lo baja;
2. transcribe con transcribir.py (los mismos parámetros que en local: Whisper
large-v3-turbo, beam 1, VAD, marcas por palabra) → <id>.json;
3. separa voces con diarizar.py (pyannote) → <id>.voces.json;
4. sube a gs://BUCKET/hecho/ primero <id>.voces.json y al final <id>.json
(el .json es la señal de «terminado» para la recogida), borra el audio de
pendiente/ y su reserva. Si pendiente/ queda vacío, espera ESPERA segundos por
si llegan audios nuevos (el ordenador sube más mientras la máquina trabaja) y,
si no llega nada, acaba. Cada JSON lleva la máquina y los segundos de cada paso.
No escribe en ninguna base: la recogida y la carga se hacen en el ordenador
(R/nube.R). Trabajo técnico: el texto es candidato, como el de la cadena local.
"""

import json, os, socket, subprocess, sys, time

BUCKET, K, N = sys.argv[1], int(sys.argv[2]), int(sys.argv[3])
COD, TRAB = "/opt/codigo", f"/opt/trabajo/{K}"
os.makedirs(TRAB, exist_ok=True)
PY = sys.executable
HOST = socket.gethostname()
# 15 min sin audios nuevos → acabar
ESPERA = int(os.environ.get("ESPERA", "900"))


def gs(*args, check=True, entrada=None):
    return subprocess.run(
        ["gcloud", "storage", *args],
        check=check,
        capture_output=True,
        text=True,
        input=entrada,
    )


def libres():
    r = gs("ls", f"{BUCKET}/pendiente/", check=False)
    xs = sorted(
        l.strip()
        for l in r.stdout.splitlines()
        if l.strip() and not l.strip().endswith("/")
    )
    # cada trabajador empieza por un sitio distinto
    return xs[K % max(len(xs), 1) :] + xs[: K % max(len(xs), 1)]


def reservar(nombre):
    r = gs(
        "cp",
        "--if-generation-match=0",
        "-",
        f"{BUCKET}/reserva/{nombre}",
        check=False,
        entrada=f"{HOST}-{K}",
    )
    return r.returncode == 0


def liberar(nombre):
    gs("rm", f"{BUCKET}/reserva/{nombre}", check=False)


def procesar(url):
    nombre = url.rsplit("/", 1)[1]
    base = nombre.rsplit(".", 1)[0]
    audio, sal, voces = (
        f"{TRAB}/{nombre}",
        f"{TRAB}/{base}.json",
        f"{TRAB}/{base}.voces.json",
    )
    try:
        if gs("cp", url, audio, check=False).returncode != 0:
            # otro ya lo terminó (ya no está en pendiente/)
            return False
        t0 = time.time()
        subprocess.run(
            [
                PY,
                "-I",
                f"{COD}/transcribir.py",
                audio,
                sal,
                "--modelo",
                "large-v3-turbo",
                "--idioma",
                "es",
            ],
            check=True,
        )
        t1 = time.time()
        if os.environ.get("HF_TOKEN"):
            subprocess.run(
                [PY, "-I", f"{COD}/diarizar.py", audio, sal, voces], check=True
            )
        t2 = time.time()
        # el .json, el último: señal de terminado
        for f in (voces, sal):
            if not os.path.exists(f):
                continue
            with open(f, encoding="utf-8") as h:
                j = json.load(h)
            j["nube"] = {
                "maquina": HOST,
                "trabajador": K,
                "trabajadores": N,
                "s_transcribir": round(t1 - t0, 1),
                "s_voces": round(t2 - t1, 1),
            }
            with open(f, "w", encoding="utf-8") as h:
                json.dump(j, h, ensure_ascii=False)
            gs("cp", f, f"{BUCKET}/hecho/")
        gs("rm", url)
        print(
            f"{time.strftime('%H:%M:%S')} [{K}] {base}: transcribir "
            f"{t1 - t0:.0f} s · voces {t2 - t1:.0f} s",
            flush=True,
        )
        return True
    except subprocess.CalledProcessError as e:
        print(f"[{K}] {base}: error {e}", flush=True)
        gs("mv", url, f"{BUCKET}/error/{nombre}", check=False)
        return True
    finally:
        liberar(nombre)
        for f in (audio, sal, voces):
            if os.path.exists(f):
                os.remove(f)


vacio_desde = None
while True:
    hecho = False
    for url in libres():
        nombre = url.rsplit("/", 1)[1]
        if not reservar(nombre):
            continue
        procesar(url)
        hecho = True
        # volver a listar: puede haber audios nuevos
        break
    if hecho:
        vacio_desde = None
        continue
    vacio_desde = vacio_desde or time.time()
    if time.time() - vacio_desde > ESPERA:
        break
    time.sleep(60)
