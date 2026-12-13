"""Transcripción local con faster-whisper (y diarización opcional con pyannote).

Uso:  .venv/bin/python -I procesos/20_transcribir/transcribir.py AUDIO
      SALIDA.json [--modelo large-v3-turbo]
[--idioma es] [--diarizar]

Escribe un JSON con la herramienta, el modelo, el idioma y los segmentos
(inicio, fin, texto, probabilidad media y palabras con sus marcas de tiempo).
Con --diarizar añade a cada segmento la etiqueta de voz (SPEAKER_00…) que más
se solapa con él. La diarización necesita HF_TOKEN y haber aceptado las
condiciones del modelo pyannote/speaker-diarization-community-1 en Hugging Face.

Servidor por GPU (2026-11-10): si procesos/20_transcribir/asr_servidor.py está
vivo para la GPU de CUDA_VISIBLE_DEVICES, se le pasa el trabajo y se espera
(modelo ya cargado, un trabajo cada vez por GPU y carril). Si no hay servidor
(p. ej. en la nube) o se cae, se hace aquí como siempre. El JSON es el mismo por
las dos vías.

Lenguas cooficiales (2026-11-11, notas/experimento_asr_cooficiales.md): --idioma
es|ca|gl|eu  fuerza la lengua con el modelo elegido para ella (lo de siempre
para «es»: el JSON no cambia); --idioma auto --lenguas ca,es audio mixto: el
detector de lengua de Whisper (large-v3-turbo) mira cada ventana de 30 s
eligiendo solo entre las lenguas candidatas; las ventanas seguidas de la misma
lengua forman un tramo (el corte se lleva al silencio más cercano) y cada tramo
se transcribe con el modelo elegido para su lengua
(modelo/transcripcion/modelos_asr.csv, elegido = 1). Cada segmento lleva su
«idioma»; el JSON, «idiomas» (segundos por lengua) y «tramos_idioma». --modelo
nombre de Whisper o alias de modelo/transcripcion/modelos_asr.csv. El servidor
de la GPU solo hace large-v3-turbo con lengua forzada; lo demás, aquí.

Es trabajo técnico: el texto resultante siempre es candidato.
"""

import argparse, json, math, os, socket, sys

BEAM = 1
MODELO_SERVIDOR = "large-v3-turbo"
RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
MODELOS_CSV = os.path.join(RAIZ, "modelo", "transcripcion", "modelos_asr.csv")
# detector de lengua por ventana (medido el 2026-11-11: eu/es y ca/es con
# prob. > 0,9)
DETECTOR = "large-v3-turbo"


def _modelos():
    import csv

    try:
        return list(csv.DictReader(open(MODELOS_CSV, encoding="utf-8")))
    except OSError:
        return []


def ruta_modelo(nombre):
    """Alias de modelos_asr.csv → ruta local (relativa a la raíz); si no, el
    nombre tal cual (p. ej. large-v3-turbo)."""
    for r in _modelos():
        if r["alias"] == nombre and r.get("ruta"):
            return os.path.join(RAIZ, r["ruta"])
    return nombre


def modelo_de(lengua):
    """Alias del modelo elegido para una lengua (elegido = 1);
    large-v3-turbo si no hay."""
    for r in _modelos():
        if r.get("idioma") == lengua and r.get("elegido") == "1":
            return r["alias"]
    return MODELO_SERVIDOR


def lengua_por_ventana(m, a, candidatas, ventana=30):
    """[(inicio_s, fin_s, lengua, prob)] por ventana de 30 s; solo entre las
    candidatas."""
    from faster_whisper.audio import pad_or_trim

    n = 16000 * ventana
    out = []
    for i in range(0, len(a), n):
        x = a[i : i + n]
        # cola de menos de 1 s: con la ventana anterior
        if len(x) < 16000 and out:
            out[-1] = (out[-1][0], len(a) / 16000, out[-1][2], out[-1][3])
            break
        r = dict(
            (t[2:-2], p)
            for t, p in m.model.detect_language(
                m.encode(pad_or_trim(m.feature_extractor(x)))
            )[0]
        )
        c = max(candidatas, key=lambda k: r.get(k, 0.0))
        out.append(
            (i / 16000, min(len(a), i + n) / 16000, c, round(r.get(c, 0.0), 3))
        )
    # una ventana suelta y dudosa entre dos de la misma lengua toma la de sus
    # vecinas
    for k in range(1, len(out) - 1):
        if out[k - 1][2] == out[k + 1][2] != out[k][2] and out[k][3] < 0.7:
            out[k] = (out[k][0], out[k][1], out[k - 1][2], out[k][3])
    return out


def tramos_de(ventanas, a):
    """Junta ventanas seguidas de la misma lengua y lleva cada corte al
    silencio más cercano (±8 s)."""
    from faster_whisper.vad import get_speech_timestamps

    t = []
    for ini, fin, lg, _ in ventanas:
        if t and t[-1][2] == lg:
            t[-1][1] = fin
        else:
            t.append([ini, fin, lg])
    if len(t) > 1:
        habla = get_speech_timestamps(a)
        huecos = [
            ((habla[k]["end"] + habla[k + 1]["start"]) / 32000)
            for k in range(len(habla) - 1)
        ]
        for k in range(len(t) - 1):
            b = t[k][1]
            cerca = [
                h
                for h in huecos
                if abs(h - b) <= 8 and t[k][0] < h < t[k + 1][1]
            ]
            if cerca:
                b = min(cerca, key=lambda h: abs(h - b))
            t[k][1] = t[k + 1][0] = round(b, 2)
    return t


def esperar_memoria_gpu(gb=4.5, tope_s=1800, paso_s=30):
    """2026-11-16 (usuario, propuesta de `optimizacion`): antes de cargar
    Whisper en local, espera a que la GPU tenga memoria libre (los
    servidores de ASR la comparten) en vez de fallar con «CUDA out of
    memory». Mira la GPU de CUDA_VISIBLE_DEVICES (o la 0) con nvidia-smi; si
    no puede medir o se agota el tope, sigue."""
    import subprocess, time

    gpu = (os.environ.get("CUDA_VISIBLE_DEVICES") or "0").split(",")[
        0
    ].strip() or "0"
    fin = time.time() + tope_s
    while True:
        try:
            libre = (
                float(
                    subprocess.run(
                        [
                            "nvidia-smi",
                            "--query-gpu=memory.free",
                            "--format=csv,noheader,nounits",
                            "-i",
                            gpu,
                        ],
                        capture_output=True,
                        text=True,
                        timeout=20,
                    )
                    .stdout.strip()
                    .splitlines()[0]
                )
                / 1024
            )
        except Exception:
            return
        if libre >= gb or time.time() > fin:
            return
        print(
            f"GPU {gpu}: {libre:.1f} GB libres; espero {paso_s} s a tener "
            f"{gb} GB",
            file=sys.stderr,
            flush=True,
        )
        time.sleep(paso_s)


def transcribir_auto(audio, candidatas, progreso=True, m_detector=None):
    """Audio mixto: lengua por ventana, tramos y cada tramo con el modelo de
    su lengua. Devuelve (out, info, extra)."""
    import types, gc
    from faster_whisper import WhisperModel, decode_audio

    a = decode_audio(audio)
    if m_detector is None:
        esperar_memoria_gpu()
    det = m_detector or WhisperModel(
        DETECTOR, device="cuda", compute_type="float16"
    )
    ventanas = lengua_por_ventana(det, a, candidatas)
    tramos = tramos_de(ventanas, a)
    por_modelo = {}
    # primero los del detector (ya cargado)
    for tr in sorted(tramos, key=lambda t: modelo_de(t[2]) != DETECTOR):
        por_modelo.setdefault(modelo_de(tr[2]), []).append(tr)
    out = []
    for alias, trs in por_modelo.items():
        if alias != DETECTOR and det is not None and m_detector is None:
            # se suelta antes de cargar otro (memoria de la GPU compartida)
            del det
            gc.collect()
            det = None
        if not (alias == DETECTOR and det is not None):
            esperar_memoria_gpu()
        m = (
            det
            if alias == DETECTOR and det is not None
            else WhisperModel(
                ruta_modelo(alias), device="cuda", compute_type="float16"
            )
        )
        for ini, fin, lg in trs:
            seg, _ = transcribir(
                m, a[int(ini * 16000) : int(fin * 16000)], lg, progreso=False
            )
            for x in seg:
                x["inicio"] = round(x["inicio"] + ini, 2)
                x["fin"] = round(x["fin"] + ini, 2)
                for w in x["palabras"]:
                    w["inicio"] = round(w["inicio"] + ini, 2)
                    w["fin"] = round(w["fin"] + ini, 2)
                x["idioma"] = lg
            out.extend(seg)
            if progreso:
                print(
                    f"tramo {ini:.0f}-{fin:.0f} s · {lg} · {alias}",
                    file=sys.stderr,
                    flush=True,
                )
        if m is not det:
            del m
            gc.collect()
    det = None
    out.sort(key=lambda x: x["inicio"])
    seg_lg = {}
    for x in out:
        seg_lg[x["idioma"]] = (
            seg_lg.get(x["idioma"], 0) + x["fin"] - x["inicio"]
        )
    idiomas = {
        k: round(v, 1) for k, v in sorted(seg_lg.items(), key=lambda z: -z[1])
    }
    info = types.SimpleNamespace(
        language=next(iter(idiomas), candidatas[0]), duration=len(a) / 16000
    )
    extra = {
        "idioma_pedido": "auto",
        "lenguas_candidatas": candidatas,
        "idiomas": idiomas,
        "modelos": {lg: modelo_de(lg) for lg in candidatas},
        "tramos_idioma": [
            {"inicio": i, "fin": f, "idioma": lg, "modelo": modelo_de(lg)}
            for i, f, lg in tramos
        ],
        "ventanas_idioma": [[i, lg, p] for i, _, lg, p in ventanas],
        "detector": DETECTOR,
    }
    return out, info, extra


def enchufe(carril, gpu=None):
    """Socket del carril (whisper|voces) del servidor de la GPU (la de
    CUDA_VISIBLE_DEVICES; sin ella, la 0)."""
    if gpu is None:
        gpu = (os.environ.get("CUDA_VISIBLE_DEVICES") or "0").split(",")[
            0
        ].strip() or "0"
    return os.path.join(RAIZ, "data", f".asr_gpu{gpu}.{carril}.sock")


def servidor_pedir(carril, trabajo):
    """Manda el trabajo al carril del servidor de esta GPU y espera. None si
    no hay servidor o se cortó (entonces quien llama lo hace en local); si
    no, la respuesta."""
    if os.environ.get("REALIDAD_ASR_LOCAL") == "1":
        return None
    ruta = enchufe(carril)
    if not os.path.exists(ruta):
        return None
    try:
        s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        s.connect(ruta)
    except OSError:
        return None
    # el servidor manda una línea cada 30 s; si calla, se da por caído
    s.settimeout(150)
    try:
        s.sendall((json.dumps(trabajo) + "\n").encode())
        f = s.makefile("r", encoding="utf-8")
        # el servidor puede mandar líneas de espera antes de la respuesta
        for linea in f:
            r = json.loads(linea)
            if "ok" in r:
                return r
        return None  # se cerró sin respuesta (servidor caído): en local
    except (OSError, ValueError):
        return None
    finally:
        s.close()


def diarizar(audio, pipeline=None):
    import subprocess, tempfile, torch

    p = pipeline
    if p is None:
        from pyannote.audio import Pipeline

        p = Pipeline.from_pretrained(
            "pyannote/speaker-diarization-community-1",
            token=os.environ.get("HF_TOKEN"),
        )
        p.to(torch.device("cuda"))
        # paso 0,2 como procesos/20_transcribir/diarizar.py (2026-11-11)
        p._segmentation.step = 0.2 * p._segmentation.duration
    # pyannote no lee la duración de algunos contenedores (webm/opus): se le
    # pasa una copia temporal en wav mono de 16 kHz; el archivo no se toca
    with tempfile.TemporaryDirectory() as tmp:
        wav = os.path.join(tmp, "audio.wav")
        subprocess.run(
            [
                "ffmpeg",
                "-loglevel",
                "error",
                "-i",
                audio,
                "-ac",
                "1",
                "-ar",
                "16000",
                wav,
            ],
            check=True,
        )
        salida = p(wav)
    d = getattr(salida, "speaker_diarization", salida)
    return [(t.start, t.end, h) for t, _, h in d.itertracks(yield_label=True)]


def transcribir(m, audio, idioma, progreso=True):
    """Whisper con los parámetros de producción sobre un modelo ya cargado."""
    try:
        return _transcribir(m, audio, idioma, progreso, vad=True)
    except IndexError:
        # faster-whisper falla al alinear palabras en algún tramo que deja el
        # VAD (find_alignment); sin VAD sí sale y conserva las palabras
        # (pie_81a5e6a76d7d642b, 2026-12-13: 657 reintentos en bucle)
        print("IndexError al alinear: repito sin VAD", file=sys.stderr)
        return _transcribir(m, audio, idioma, progreso, vad=False)


def _transcribir(m, audio, idioma, progreso, vad):
    # beam 1 desde el 2026-11-06: misma calidad medible que beam 5 y 1,3-3 veces
    # más rápido (notas/experimento_asr_2026-11-06.md)
    # condition_on_previous_text=False desde el 2026-11-10: con el contexto
    # previo, Whisper cae a veces en un modo de frases cortas sin puntuación y
    # lo arrastra el resto del audio (un tercio del texto de nov. 2026 salió
    # así). Sin contexto: 2 % sin puntuar en vez de hasta 24 %, 27 % más rápido
    # y solo pierde muletillas («no», «pues», «eh») y repeticiones de anuncios
    # (notas/experimento_asr_2026-11-10.md). De uno en uno: el modo por lotes de
    # faster-whisper es más rápido pero se salta frases enteras (pruebas del
    # 2026-11-02, 2026-11-06 y 2026-11-10).
    segs, info = m.transcribe(
        audio,
        language=idioma or None,
        word_timestamps=True,
        vad_filter=vad,
        beam_size=BEAM,
        condition_on_previous_text=False,
    )
    out = []
    for s in segs:
        out.append(
            {
                "inicio": round(s.start, 2),
                "fin": round(s.end, 2),
                "texto": s.text.strip(),
                "prob_media": round(math.exp(s.avg_logprob), 4),
                "palabras": [
                    {
                        "inicio": round(w.start, 2),
                        "fin": round(w.end, 2),
                        "palabra": w.word,
                        "prob": round(w.probability, 4),
                    }
                    for w in (s.words or [])
                ],
            }
        )
        if progreso:
            print(
                f"\r{s.end:8.1f} / {info.duration:.1f} s",
                end="",
                file=sys.stderr,
                flush=True,
            )
    if progreso:
        print(file=sys.stderr)
    return out, info


def poner_voces(out, pistas):
    for s in out:
        solape = {}
        for ini, fin, h in pistas:
            x = min(fin, s["fin"]) - max(ini, s["inicio"])
            if x > 0:
                solape[h] = solape.get(h, 0) + x
        s["hablante"] = max(solape, key=solape.get) if solape else None


def escribir(salida, out, info, modelo, diarizada, extra=None):
    from faster_whisper import __version__ as fw_version

    d = {
        "herramienta": f"faster-whisper {fw_version}",
        "modelo": modelo,
        "beam_size": BEAM,
        "condition_on_previous_text": False,
        "idioma": info.language,
        "duracion_s": round(info.duration, 2),
        "diarizada": bool(diarizada),
        "segmentos": out,
    }
    if extra:  # solo en modo auto: con lengua forzada el JSON es el de siempre
        d.update(extra)
    with open(salida, "w", encoding="utf-8") as f:
        json.dump(d, f, ensure_ascii=False)


def main():
    a = argparse.ArgumentParser()
    a.add_argument("audio")
    a.add_argument("salida")
    a.add_argument("--modelo", default="large-v3-turbo")
    a.add_argument("--idioma", default="es")
    a.add_argument("--diarizar", action="store_true")
    a.add_argument(
        "--lenguas",
        default="",
        help="candidatas para --idioma auto, p. ej. ca,es (por defecto es,"
        "ca,gl,eu)",
    )
    o = a.parse_args()

    if o.idioma in ("", "auto"):
        cand = [x.strip() for x in o.lenguas.split(",") if x.strip()] or [
            "es",
            "ca",
            "gl",
            "eu",
        ]
        out, info, extra = transcribir_auto(o.audio, cand)
        if o.diarizar:
            poner_voces(out, diarizar(o.audio))
        modelo = "+".join(
            dict.fromkeys(t["modelo"] for t in extra["tramos_idioma"])
        )
        escribir(o.salida, out, info, modelo, o.diarizar, extra)
        return

    # con --diarizar, en local (el servidor separa los carriles)
    if o.modelo == MODELO_SERVIDOR and not o.diarizar:
        r = servidor_pedir(
            "whisper",
            {
                "op": "transcribir",
                "audio": os.path.abspath(o.audio),
                "salida": os.path.abspath(o.salida),
                "idioma": o.idioma,
            },
        )
        if r is not None:
            if r["ok"]:
                return
            sys.exit(f"Servidor de ASR: {r.get('error')}")

    from faster_whisper import WhisperModel

    esperar_memoria_gpu()
    m = WhisperModel(
        ruta_modelo(o.modelo), device="cuda", compute_type="float16"
    )
    out, info = transcribir(m, o.audio, o.idioma)
    if o.diarizar:
        poner_voces(out, diarizar(o.audio))
    escribir(o.salida, out, info, o.modelo, o.diarizar)


if __name__ == "__main__":
    main()
