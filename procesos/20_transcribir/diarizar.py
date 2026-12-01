"""Diarización (separar voces) sobre una transcripción ya hecha, con pyannote.

Uso:  .venv/bin/python -I procesos/20_transcribir/diarizar.py AUDIO
      TRANSCRIPCION.json SALIDA.json [--paso 0.2]

No vuelve a transcribir: lee los segmentos de TRANSCRIPCION.json (salida de
transcribir.py), escucha el audio solo para separar voces y escribe en
SALIDA.json los mismos segmentos con la etiqueta de voz (SPEAKER_00…) que más
se solapa con cada uno. El JSON original no se toca.

Necesita HF_TOKEN y haber aceptado las condiciones del modelo
pyannote/speaker-diarization-community-1 en Hugging Face.

Servidor por GPU (2026-11-10): si procesos/20_transcribir/asr_servidor.py está
vivo para esta GPU, le pasa el trabajo y espera; si no (p. ej. en la nube), lo
hace aquí. El JSON es el mismo por las dos vías.

Paso de segmentación (2026-11-11, notas/plan_optimizacion.md): 0,2 de la ventana
en vez del 0,1 de fábrica (variante d′). Frente a DebatES, +0,16 puntos en
conjunto y ~60 % más rápido. Se aplica igual en local y en el servidor; el JSON
lo guarda en «diarizacion_paso». Para volver a 0,1 en un trabajo: --paso 0.1.

Es trabajo técnico: quién es cada voz lo decide una persona al verificar.
"""

import argparse, json, os, sys

MODELO = "pyannote/speaker-diarization-community-1"
PASO = 0.2  # fracción de la ventana de segmentación (pyannote trae 0.1)


def onda(audio, tasa=16000):
    """Decodifica el audio entero a memoria (mono, 16 kHz) con ffmpeg.

    Pasar la ruta hace que pyannote lea el fichero comprimido por trozos, y en
    algunos (mp3/opus) el último trozo trae menos muestras de las esperadas y
    falla. Con la onda en memoria la duración es exacta.
    """
    import subprocess, numpy as np, torch

    crudo = subprocess.run(
        [
            "ffmpeg",
            "-nostdin",
            "-v",
            "error",
            "-i",
            audio,
            "-ac",
            "1",
            "-ar",
            str(tasa),
            "-f",
            "f32le",
            "-",
        ],
        check=True,
        capture_output=True,
    ).stdout
    return {
        "waveform": torch.from_numpy(
            np.frombuffer(crudo, np.float32).copy()
        ).unsqueeze(0),
        "sample_rate": tasa,
    }


def cargar():
    from pyannote.audio import Pipeline
    import torch

    p = Pipeline.from_pretrained(MODELO, token=os.environ.get("HF_TOKEN"))
    p.to(torch.device("cuda"))
    return p


def fijar_paso(p, paso=PASO):
    """Paso de la ventana deslizante de segmentación, como fracción de su
    duración."""
    p._segmentation.step = paso * p._segmentation.duration


def pistas(audio, pipeline=None, paso=PASO):
    p = pipeline or cargar()
    fijar_paso(p, paso)
    salida = p(onda(audio))
    d = getattr(salida, "speaker_diarization", salida)
    return [(t.start, t.end, h) for t, _, h in d.itertracks(yield_label=True)]


def etiquetar(audio, entrada, salida, pipeline=None, paso=PASO):
    with open(entrada, encoding="utf-8") as f:
        j = json.load(f)
    pp = pistas(audio, pipeline, paso)
    for s in j["segmentos"]:
        solape = {}
        for ini, fin, h in pp:
            x = min(fin, s["fin"]) - max(ini, s["inicio"])
            if x > 0:
                solape[h] = solape.get(h, 0) + x
        s["hablante"] = max(solape, key=solape.get) if solape else None
    import pyannote.audio

    j["diarizada"] = True
    j["diarizacion"] = f"pyannote.audio {pyannote.audio.__version__} {MODELO}"
    j["diarizacion_paso"] = paso
    p = pipeline
    # parámetros del servidor (lotes): no cambian el resultado, solo la
    # velocidad
    if p is not None:
        j["diarizacion_lotes"] = {
            "embeddings": p.embedding_batch_size,
            "segmentacion": p.segmentation_batch_size,
        }
    with open(salida, "w", encoding="utf-8") as f:
        json.dump(j, f, ensure_ascii=False)


def main():
    a = argparse.ArgumentParser()
    a.add_argument("audio")
    a.add_argument("entrada")
    a.add_argument("salida")
    a.add_argument(
        "--paso",
        type=float,
        default=None,
        help=f"fracción de la ventana de segmentación (por defecto {PASO}; "
        "pyannote trae 0.1)",
    )
    o = a.parse_args()
    audio, entrada, salida = o.audio, o.entrada, o.salida
    try:  # el cliente del servidor vive en transcribir.py (mismo directorio)
        sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
        from transcribir import servidor_pedir
    except Exception:
        servidor_pedir = None
    if servidor_pedir:
        trabajo = {
            "op": "diarizar",
            "audio": os.path.abspath(audio),
            "entrada": os.path.abspath(entrada),
            "salida": os.path.abspath(salida),
        }
        # sin --paso manda el del servidor (el mismo PASO de este archivo)
        if o.paso is not None:
            trabajo["paso"] = o.paso
        r = servidor_pedir("voces", trabajo)
        if r is not None:
            if r["ok"]:
                return
            sys.exit(f"Servidor de ASR: {r.get('error')}")
    etiquetar(audio, entrada, salida, paso=PASO if o.paso is None else o.paso)


if __name__ == "__main__":
    main()
