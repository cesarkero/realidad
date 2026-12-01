"""Servidor de ASR por GPU y carril: el modelo cargado una vez, un trabajo cada
vez.

Uso:  procesos/20_transcribir/asr_servidor.sh <gpu>     (arranca los dos
      carriles, con cerrojo, parada y registro)
.venv/bin/python -I procesos/20_transcribir/asr_servidor.py <gpu> whisper|voces

Dos carriles por GPU, cada uno en su propio proceso y con su socket
(data/.asr_gpu<gpu>.<carril>.sock):
- whisper: Whisper large-v3-turbo (procesos/20_transcribir/transcribir.py le
  pasa los trabajos);
- voces:   pyannote community-1 (procesos/20_transcribir/diarizar.py).
Los clientes le pasan el trabajo si el carril está vivo (si no, lo hacen ellos
como siempre) y esperan; el JSON lo escribe el servidor con el mismo código que
los scripts.

Por qué así (medido el 2026-11-10/11, notas/plan_optimizacion.md):
- Whisper y pyannote a la vez en la misma GPU rinden un ~8 % más que uno detrás
de otro; dos Whisper a la vez, solo un 7 % más y con el doble de memoria.
- Procesos separados: si pyannote corre en el mismo proceso que Whisper, la
transcripción siguiente sale distinta (ruido numérico de la GPU compartida);
cada uno en su proceso, el JSON es idéntico byte a byte al de los scripts.
- Memoria fija (~2,5 GB Whisper; pyannote hasta ~9 GB con lotes de 128 y se
libera tras cada trabajo): sin varios procesos que se pisan (los «CUDA out
of memory» al cargar) y sin recargar los modelos en cada trabajo.
- Lotes de pyannote a 128 (en vez de 32): mismo resultado, un 11 % más rápido.
- Paso de segmentación 0,2 (variante d′, 2026-11-11): D.PASO por defecto; un
trabajo puede pedir otro con "paso" (p. ej. {"paso": 0.1}, el de fábrica).

Prioridad: lo nuevo de la cola antes que la retranscripción (salidas
«.rAAAAMMDD.»); dentro, por orden de llegada. Mientras un trabajo espera, el
servidor manda una línea cada 30 s; si el cliente se va, su trabajo se salta.
Parada: touch procesos/PARAR_ASR.<gpu> (o PARAR_ASR, todas): deja de aceptar,
acaba lo que está en curso y cierra el resto sin respuesta (los clientes lo
hacen en local). Estado: data/.asr_gpu<gpu>.<carril>.estado.json.
asistente:claude."""

import itertools, json, os, queue, re, socket, sys, threading, time, traceback

GPU = sys.argv[1] if len(sys.argv) > 1 else "0"
CARRIL = sys.argv[2] if len(sys.argv) > 2 else "whisper"
OP = {"whisper": "transcribir", "voces": "diarizar"}[CARRIL]
os.environ["CUDA_VISIBLE_DEVICES"] = GPU
# pyannote desde la caché local; sin token ni red
os.environ.setdefault("HF_HUB_OFFLINE", "1")
DIR = os.path.dirname(os.path.realpath(__file__))
RAIZ = os.path.dirname(os.path.dirname(DIR))  # DIR = procesos/20_transcribir
sys.path.insert(0, DIR)
# noqa: E402  (mismo código que los scripts: mismo JSON)
import transcribir as T
import diarizar as D  # noqa: E402

SOCK = T.enchufe(CARRIL, GPU)
ESTADO = SOCK[: -len(".sock")] + ".estado.json"
PARAR = [
    os.path.join(RAIZ, "procesos", "PARAR_ASR"),
    os.path.join(RAIZ, "procesos", f"PARAR_ASR.{GPU}"),
]
RETRANSCRIPCION = re.compile(r"\.r\d{8}\.")
LOTE_PYANNOTE = int(os.environ.get("ASR_LOTE_PYANNOTE", "128"))


def log(*a):
    print(
        time.strftime("%Y-%m-%d %H:%M:%S"),
        f"[gpu{GPU} {CARRIL}]",
        *a,
        flush=True,
    )


def parar():
    return any(os.path.exists(p) for p in PARAR)


class Trabajo:
    def __init__(self, d, conn):
        self.d, self.conn = d, conn
        self.hecho = threading.Event()
        self.cancelado = False
        self.respuesta = None
        self.llegada = time.time()
        self.prio = 1 if RETRANSCRIPCION.search(d.get("salida", "")) else 0


cola = queue.PriorityQueue()
orden = itertools.count()
cerrojo = threading.Lock()
estado = {
    "gpu": GPU,
    "carril": CARRIL,
    "pid": os.getpid(),
    "desde": time.time(),
    "en_curso": None,
    "en_cola": 0,
    "hechos": 0,
    "fallidos": 0,
    "audio_s": 0.0,
    "gpu_s": 0.0,
}


def guardar_estado():
    with cerrojo:
        estado["en_cola"] = cola.qsize()
        estado["actualizado"] = time.time()
        tmp = ESTADO + ".tmp"
        with open(tmp, "w") as f:
            json.dump(estado, f)
        os.replace(tmp, ESTADO)


def atender(conn):
    """Un hilo por cliente: lee el trabajo, lo encola y espera mandando
    señales de vida."""
    try:
        t = Trabajo(
            json.loads(conn.makefile("r", encoding="utf-8").readline()), conn
        )
    except Exception:
        conn.close()
        return
    if t.d.get("op") != OP or (OP == "transcribir" and t.d.get("diarizar")):
        t.respuesta = {
            "ok": False,
            "error": f"este carril ({CARRIL}) no hace {t.d.get('op')}",
        }
        t.hecho.set()
    else:
        cola.put((t.prio, next(orden), t))
        guardar_estado()
    try:
        while not t.hecho.wait(30):
            conn.sendall(b'{"espera": 1}\n')
        conn.sendall((json.dumps(t.respuesta) + "\n").encode())
    except OSError:
        t.cancelado = True  # el cliente se fue
    finally:
        conn.close()


def escuchar(srv):
    while True:
        try:
            conn, _ = srv.accept()
        except OSError:
            return
        threading.Thread(target=atender, args=(conn,), daemon=True).start()


def main():
    t0 = time.time()
    if CARRIL == "whisper":
        from faster_whisper import WhisperModel

        modelo = WhisperModel(
            T.MODELO_SERVIDOR, device="cuda", compute_type="float16"
        )
        nombre = T.MODELO_SERVIDOR
    else:
        import torch

        modelo = D.cargar()
        modelo.embedding_batch_size = LOTE_PYANNOTE
        modelo.segmentation_batch_size = LOTE_PYANNOTE
        D.fijar_paso(modelo)
        nombre = f"{D.MODELO} (lotes de {LOTE_PYANNOTE}, paso {D.PASO})"
    log(f"{nombre} cargado en {time.time() - t0:.1f} s")

    # el cerrojo del lanzador garantiza que no hay otro
    if os.path.exists(SOCK):
        os.unlink(SOCK)
    srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    # socket solo para el propio usuario (2026-11-30; antes 775): quien puede
    # conectarse encarga trabajos con rutas de lectura y escritura
    umask = os.umask(0o177)
    try:
        srv.bind(SOCK)
    finally:
        os.umask(umask)
    os.chmod(SOCK, 0o600)
    srv.listen(64)
    threading.Thread(target=escuchar, args=(srv,), daemon=True).start()
    log("escuchando en", SOCK)
    guardar_estado()

    while not parar():
        try:
            _, _, t = cola.get(timeout=5)
        except queue.Empty:
            continue
        if t.cancelado:
            log("saltado (el cliente se fue):", t.d.get("audio"))
            continue
        d = t.d
        ini = time.time()
        with cerrojo:
            estado["en_curso"] = {
                "audio": d.get("audio"),
                "desde": ini,
                "prio": t.prio,
            }
        guardar_estado()
        try:
            if CARRIL == "whisper":
                out, info = T.transcribir(
                    modelo, d["audio"], d.get("idioma", "es"), progreso=False
                )
                T.escribir(d["salida"], out, info, T.MODELO_SERVIDOR, False)
                dur = info.duration
            else:
                paso = float(d.get("paso", D.PASO))
                try:
                    D.etiquetar(
                        d["audio"], d["entrada"], d["salida"], modelo, paso
                    )
                except torch.OutOfMemoryError:
                    # la GPU la comparten otros procesos: se repite con los
                    # lotes de siempre (32, ~4 GB)
                    log(
                        "sin memoria con lotes de",
                        LOTE_PYANNOTE,
                        "· se repite con 32",
                    )
                    torch.cuda.empty_cache()
                    modelo.embedding_batch_size = (
                        modelo.segmentation_batch_size
                    ) = 32
                    try:
                        D.etiquetar(
                            d["audio"], d["entrada"], d["salida"], modelo, paso
                        )
                    finally:
                        modelo.embedding_batch_size = (
                            modelo.segmentation_batch_size
                        ) = LOTE_PYANNOTE
                finally:
                    # el de por defecto para el siguiente trabajo
                    D.fijar_paso(modelo)
                    # que la memoria libre vuelva para quien la mira
                    # (rehacer_asr.R, procesar.R)
                    torch.cuda.empty_cache()
                dur = (
                    json.load(open(d["salida"], encoding="utf-8")).get(
                        "duracion_s"
                    )
                    or 0
                )
            s = time.time() - ini
            t.respuesta = {"ok": True, "segundos": round(s, 1)}
            with cerrojo:
                estado["hechos"] += 1
                estado["audio_s"] += dur
                estado["gpu_s"] += s
            log(
                f"{os.path.basename(d['audio'])} · prio {t.prio} · espera "
                f"{ini - t.llegada:.0f} s · "
                + (f"paso {paso} · " if CARRIL == "voces" else "")
                + f"{dur / 60:.0f} min en {s:.0f} s ({dur / max(s, 1e-6):.0f}x)"
            )
        except Exception as e:
            t.respuesta = {"ok": False, "error": f"{type(e).__name__}: {e}"}
            with cerrojo:
                estado["fallidos"] += 1
            log(f"FALLO {d.get('audio')}: {type(e).__name__}: {e}")
            traceback.print_exc()
        with cerrojo:
            estado["en_curso"] = None
        t.hecho.set()
        guardar_estado()

    # parada: no se aceptan más; los que esperan se cierran sin respuesta (lo
    # hacen en local)
    log("parada pedida")
    srv.close()
    if os.path.exists(SOCK):
        os.unlink(SOCK)
    while not cola.empty():
        _, _, t = cola.get()
        try:
            t.conn.shutdown(socket.SHUT_RDWR)
        except OSError:
            pass
    with cerrojo:
        estado["parado"] = time.time()
    guardar_estado()
    log("fin")


if __name__ == "__main__":
    main()
