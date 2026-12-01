"""Controles de lo que llega de vast.ai antes de cargarlo en la base
(asistente:claude, 2026-11-11; requisito del usuario).

Se usa desde procesos/20_transcribir/vast_rehacer.py (cada JSON recibido) y a
mano, siempre con python3 -I: python3 -I procesos/20_transcribir/vast_validar.py
validar SAL.json VOCES.json [AUDIO]     valida un par; código 0 si pasa python3
-I procesos/20_transcribir/vast_validar.py parecido A.json B.json
% de parecido de texto (difflib) python3 -I
procesos/20_transcribir/vast_validar.py posteriori [--cada 20] [--sin-muestras]
lo de vast ya recibido: validación de todo y comprobación al azar por máquina
(escribe data/vast/control_posteriori.json)

1. Validación (cada par transcripción + voces):
- esquema: claves y tipos esperados (y ninguna otra), modelo large-v3-turbo,
  beam 1, sin contexto previo, idioma es;
- segmentos con inicio <= fin, inicios crecientes y todo dentro de la duración
  (que cuadra con la del audio, ±max(5 s, 1 %));
- voces coherentes: los mismos segmentos que la transcripción (tiempos y texto)
  y hablantes SPEAKER_NN o nada;
- tamaño: como mucho 5 MB por hora de audio (1 MB como mínimo) cada fichero;
- texto sin HTML ni scripts («<», «javascript:», «on…=») ni caracteres de
  control (tampoco saltos de línea ni
marcas de dirección o de anchura cero).
2. Comprobación al azar (regla de mayoría en
   procesos/20_transcribir/vast_rehacer.py): la pieza se repite en local
   (procesos/20_transcribir/transcribir.py, el mismo código y modelo, en la GPU
   local más
libre, por su servidor ASR) y se exige >= 98 % de parecido de texto:
difflib.SequenceMatcher palabra a palabra, normalizada (minúsculas, sin tildes,
solo letras y cifras), autojunk=False, como en experimento_asr_2026-11-11.
Registro de cada control: data/vast/control.csv."""

import csv, datetime, difflib, glob, json, math, os, random, re, subprocess, sys
import unicodedata

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
DIR_VAST = os.path.join(RAIZ, "data", "vast")
CONTROL = os.path.join(DIR_VAST, "control.csv")
DIR_LOCAL = os.path.join(DIR_VAST, "control")
UMBRAL = 98.0
MB_POR_HORA = 5.0
PELIGRO = re.compile(r"<|javascript:|\bon[a-z]+\s*=", re.I)
CONTROLES = re.compile("[\x00-\x1f\x7f-\x9f​-‏ -‮⁦-⁩﻿]")
HABLANTE = re.compile(r"^SPEAKER_\d{2,3}$")
NUM = (int, float)
CLAVES = {
    "herramienta": str,
    "modelo": str,
    "beam_size": int,
    "condition_on_previous_text": bool,
    "idioma": str,
    "duracion_s": NUM,
    "diarizada": bool,
    "segmentos": list,
}
CLAVES_VOCES = {
    "diarizacion": str,
    "diarizacion_paso": NUM,
    "diarizacion_lotes": dict,
}
SEG = {
    "inicio": NUM,
    "fin": NUM,
    "texto": str,
    "prob_media": NUM,
    "palabras": list,
}
PAL = {"inicio": NUM, "fin": NUM, "palabra": str, "prob": NUM}
EXT_AUDIO = (
    ".opus",
    ".mp3",
    ".m4a",
    ".mp4",
    ".webm",
    ".ogg",
    ".wav",
    ".aac",
    ".flac",
    ".mka",
)


class Invalido(Exception):
    pass


def _tipo(v, t):
    if t is int or t == NUM:
        if isinstance(v, bool):
            return False
    if not isinstance(v, t):
        return False
    if isinstance(v, float) and not math.isfinite(v):
        return False
    return True


def _texto(s, donde):
    if PELIGRO.search(s):
        raise Invalido(f"{donde}: HTML o script en el texto: {s[:80]!r}")
    if CONTROLES.search(s):
        raise Invalido(f"{donde}: carácter de control en el texto: {s[:80]!r}")


def _cargar(ruta):
    def no_const(x):
        raise Invalido(
            f"{os.path.basename(ruta)}: constante no válida en JSON ({x})"
        )

    with open(ruta, encoding="utf-8") as f:
        return json.load(f, parse_constant=no_const)


def duracion_audio(audio):
    r = subprocess.run(
        [
            "ffprobe",
            "-v",
            "error",
            "-show_entries",
            "format=duration",
            "-of",
            "default=nw=1:nk=1",
            audio,
        ],
        capture_output=True,
        text=True,
        timeout=120,
    )
    try:
        return float(r.stdout.strip())
    except ValueError:
        return None


def _uno(ruta, voces, dur_audio):
    nom = os.path.basename(ruta)
    j = _cargar(ruta)
    if not isinstance(j, dict):
        raise Invalido(f"{nom}: no es un objeto")
    permitidas = set(CLAVES) | (set(CLAVES_VOCES) if voces else set())
    otras = set(j) - permitidas
    if otras:
        raise Invalido(f"{nom}: claves inesperadas {sorted(otras)}")
    for k, t in list(CLAVES.items()) + (
        list(CLAVES_VOCES.items())[:2] if voces else []
    ):
        if k not in j or not _tipo(j[k], t):
            raise Invalido(f"{nom}: falta o tipo erróneo en «{k}»")
    if (
        j["modelo"] != "large-v3-turbo"
        or j["beam_size"] != 1
        or j["condition_on_previous_text"] is not False
        or j["idioma"] != "es"
    ):
        raise Invalido(f"{nom}: parámetros distintos de los de producción")
    if not j["herramienta"].startswith("faster-whisper "):
        raise Invalido(
            f"{nom}: herramienta inesperada {j['herramienta'][:40]!r}"
        )
    _texto(j["herramienta"], nom)
    dur = float(j["duracion_s"])
    if not 0 < dur < 12 * 3600:
        raise Invalido(f"{nom}: duración imposible ({dur})")
    if dur_audio is not None and abs(dur - dur_audio) > max(
        5.0, 0.01 * dur_audio
    ):
        raise Invalido(
            f"{nom}: duración {dur:.1f} s y el audio dura {dur_audio:.1f} s"
        )
    tam = os.path.getsize(ruta)
    if tam > max(1e6, MB_POR_HORA * 1e6 * dur / 3600):
        raise Invalido(
            f"{nom}: {tam / 1e6:.1f} MB para {dur / 3600:.2f} h (máximo "
            f"{MB_POR_HORA} MB/h)"
        )
    if voces:
        if j["diarizada"] is not True or not j["diarizacion"].startswith(
            "pyannote.audio "
        ):
            raise Invalido(f"{nom}: voces sin diarización")
        _texto(j["diarizacion"], nom)
        if not 0 < float(j["diarizacion_paso"]) <= 1:
            raise Invalido(f"{nom}: paso de diarización fuera de rango")
        if "diarizacion_lotes" in j and not all(
            _tipo(v, int) for v in j["diarizacion_lotes"].values()
        ):
            raise Invalido(f"{nom}: lotes de diarización no válidos")
    seg = j["segmentos"]
    if not seg:
        raise Invalido(f"{nom}: sin segmentos")
    previo = -1.0
    for n, s in enumerate(seg):
        d = f"{nom} seg {n}"
        if not isinstance(s, dict):
            raise Invalido(f"{d}: no es un objeto")
        perm = set(SEG) | ({"hablante"} if voces else set())
        if set(s) - perm or any(
            k not in s or not _tipo(s[k], t) for k, t in SEG.items()
        ):
            raise Invalido(f"{d}: claves o tipos erróneos")
        if not (0 <= s["inicio"] <= s["fin"] <= dur + 1.0):
            raise Invalido(
                f"{d}: tiempos fuera de rango ({s['inicio']}–{s['fin']} de "
                f"{dur})"
            )
        if s["inicio"] < previo - 0.01:
            raise Invalido(
                f"{d}: inicio que retrocede ({previo} → {s['inicio']})"
            )
        previo = s["inicio"]
        if len(s["texto"]) > 3000:
            raise Invalido(f"{d}: texto demasiado largo")
        _texto(s["texto"], d)
        if not 0 <= s["prob_media"] <= 1:
            raise Invalido(f"{d}: prob_media fuera de rango")
        if voces:
            h = s.get("hablante")
            if h is not None and not (isinstance(h, str) and HABLANTE.match(h)):
                raise Invalido(f"{d}: hablante no válido {str(h)[:30]!r}")
        for w in s["palabras"]:
            if (
                not isinstance(w, dict)
                or set(w) != set(PAL)
                or any(not _tipo(w[k], t) for k, t in PAL.items())
            ):
                raise Invalido(f"{d}: palabra con claves o tipos erróneos")
            if (
                not (0 <= w["inicio"] <= w["fin"] <= dur + 1.0)
                or not 0 <= w["prob"] <= 1
                or len(w["palabra"]) > 200
            ):
                raise Invalido(f"{d}: palabra fuera de rango")
            _texto(w["palabra"], d)
    return j


def validar(sal, voces, audio=None):
    """None si el par pasa; si no, el motivo (texto). Lee la duración del
    audio si se da."""
    try:
        da = duracion_audio(audio) if audio else None
        a = _uno(sal, False, da)
        b = _uno(voces, True, da)
        if (
            len(a["segmentos"]) != len(b["segmentos"])
            or a["duracion_s"] != b["duracion_s"]
        ):
            raise Invalido(
                "voces y transcripción no tienen los mismos segmentos"
            )
        for x, y in zip(a["segmentos"], b["segmentos"]):
            if (
                x["inicio"] != y["inicio"]
                or x["fin"] != y["fin"]
                or x["texto"] != y["texto"]
            ):
                raise Invalido(
                    "voces y transcripción no coinciden segmento a segmento"
                )
        # tope de cordura, no de calidad: en 3.000 salidas locales, hasta 121
        # voces en una pieza y 94 por hora en una de 30 min
        nv = len({s.get("hablante") for s in b["segmentos"]} - {None})
        tope = max(200, 150 * b["duracion_s"] / 3600)
        if nv > tope:
            raise Invalido(f"{nv} voces (más de {tope:.0f})")
        return None
    except Invalido as e:
        return str(e)
    except (OSError, ValueError, UnicodeDecodeError) as e:
        return f"ilegible: {type(e).__name__}: {e}"


def _norma(t):
    t = unicodedata.normalize("NFD", t.lower())
    return re.findall(
        r"[a-zñ0-9]+", "".join(c for c in t if unicodedata.category(c) != "Mn")
    )


def palabras(ruta):
    return [w for s in _cargar(ruta)["segmentos"] for w in _norma(s["texto"])]


def parecido(a, b):
    """% de parecido de texto entre dos transcripciones (difflib palabra a
    palabra, normalizado)."""
    return round(
        100
        * difflib.SequenceMatcher(
            None, palabras(a), palabras(b), autojunk=False
        ).ratio(),
        2,
    )


def gpu_local():
    try:
        r = subprocess.run(
            [
                "nvidia-smi",
                "--query-gpu=memory.free",
                "--format=csv,noheader,nounits",
            ],
            capture_output=True,
            text=True,
            timeout=30,
        )
        libre = [float(x) for x in r.stdout.split()]
        return str(max(range(len(libre)), key=lambda i: libre[i]))
    except Exception:
        return "0"


def transcribir_local(audio, salida):
    """La misma transcripción en local
    (procesos/20_transcribir/transcribir.py, mismo modelo y parámetros; por
    el servidor ASR si está vivo)."""
    os.makedirs(os.path.dirname(salida), exist_ok=True)
    env = dict(os.environ, CUDA_VISIBLE_DEVICES=gpu_local())
    r = subprocess.run(
        [
            os.path.join(RAIZ, ".venv", "bin", "python"),
            "-I",
            os.path.join(RAIZ, "procesos", "20_transcribir", "transcribir.py"),
            audio,
            salida,
            "--modelo",
            "large-v3-turbo",
            "--idioma",
            "es",
        ],
        capture_output=True,
        text=True,
        timeout=4 * 3600,
        env=env,
        cwd=RAIZ,
    )
    if r.returncode or not os.path.exists(salida):
        raise RuntimeError(
            f"transcripción local falló ({r.returncode}): {r.stderr[-300:]}"
        )
    return salida


def comprobar(audio, sal_vast, fuente, detalle=None):
    """Repite en local y compara. Devuelve (pasa, parecido).

    Sin «segunda opinión» desde el 2026-11-11 ~18:00: en 6 de 7 fallos dos
    repeticiones locales salieron iguales (99,7–100 %) y no salvó a ninguna
    máquina; solo cambió un caso de Catalunya Ràdio (local inestable, 88 %),
    canal que ya no va a vast. Con la regla de mayoría
    (procesos/20_transcribir/vast_rehacer.py) un fallo suelto ya no
    condena."""
    loc = transcribir_local(
        audio, os.path.join(DIR_LOCAL, f"{fuente}.local.json")
    )
    p = parecido(loc, sal_vast)
    return p >= UMBRAL, p


def anotar(
    fuente, instancia, gpu, tipo, resultado, detalle="", parecido_pct=""
):
    os.makedirs(DIR_VAST, exist_ok=True)
    nuevo = not os.path.exists(CONTROL)
    with open(CONTROL, "a", newline="") as f:
        w = csv.writer(f)
        if nuevo:
            w.writerow(
                [
                    "momento",
                    "fuente",
                    "instancia",
                    "gpu",
                    "tipo",
                    "resultado",
                    "parecido",
                    "detalle",
                    "autor",
                ]
            )
        w.writerow(
            [
                datetime.datetime.now().isoformat(timespec="seconds"),
                fuente,
                instancia,
                gpu,
                tipo,
                resultado,
                parecido_pct,
                str(detalle)[:300],
                "asistente:claude",
            ]
        )


def audio_de(sal):
    """Audio local de una salida <audio sin
    ext>.large-v3-turbo.rAAAAMMDD.transcripcion.json."""
    raiz = re.sub(r"\.large-v3-turbo\.r\d{8}\.transcripcion\.json$", "", sal)
    c = [
        p
        for p in glob.glob(glob.escape(raiz) + ".*")
        if p.lower().endswith(EXT_AUDIO)
    ]
    return c[0] if len(c) == 1 else None


def muestras(n, cada=20, rnd=random):
    """Índices a comprobar entre n piezas en orden: la primera siempre y una
    al azar de cada bloque de `cada` siguientes."""
    m = {0} if n else set()
    for b in range(1, n, cada):
        m.add(rnd.randrange(b, min(b + cada, n)))
    return sorted(m)


def posteriori(cada=20, con_muestras=True):
    """Controles a posteriori de todo lo de vast ya recibido (con su
    <voces>.vast.json)."""
    prov = sorted(
        glob.glob(
            os.path.join(
                RAIZ,
                "fuentes",
                "MEDIOS",
                "**",
                "*.transcripcion.voces.json.vast.json",
            ),
            recursive=True,
        )
    )
    por_inst = {}
    for p in prov:
        d = json.load(open(p))
        voces = p[: -len(".vast.json")]
        sal = voces.replace(".transcripcion.voces.json", ".transcripcion.json")
        fuente = d.get("fuente") or os.path.basename(sal)
        por_inst.setdefault(str(d["instancia"]), []).append(
            {
                "prov": p,
                "voces": voces,
                "sal": sal,
                "audio": audio_de(sal),
                "gpu": d.get("gpu"),
                "fin": d.get("fin", ""),
                "fuente": fuente,
            }
        )
    res = {
        "momento": datetime.datetime.now().isoformat(timespec="seconds"),
        "umbral": UMBRAL,
        "cada": cada,
        "instancias": {},
    }
    rnd = random.Random()
    for inst, xs in sorted(por_inst.items()):
        xs.sort(key=lambda x: x["fin"])
        r = {
            "gpu": xs[0]["gpu"],
            "piezas": len(xs),
            "validas": 0,
            "invalidas": [],
            "comprobadas": [],
            "falla": False,
        }
        for x in xs:
            motivo = (
                validar(x["sal"], x["voces"], x["audio"])
                if x["audio"]
                else "sin audio local"
            )
            x["valida"] = motivo is None
            anotar(
                x["fuente"],
                inst,
                x["gpu"],
                "validacion_posteriori",
                "ok" if x["valida"] else "falla",
                motivo or "",
            )
            if x["valida"]:
                r["validas"] += 1
            else:
                r["invalidas"].append({"voces": x["voces"], "motivo": motivo})
                print(
                    f"[{inst}] NO VÁLIDA {os.path.basename(x['voces'])}: "
                    f"{motivo}",
                    flush=True,
                )
        if con_muestras:
            for i in muestras(len(xs), cada, rnd):
                x = xs[i]
                if not x["audio"]:
                    continue
                try:
                    ok, pc = comprobar(
                        x["audio"],
                        x["sal"],
                        os.path.basename(x["sal"]).split(".")[0],
                    )
                except Exception as e:
                    ok, pc = False, None
                    print(
                        f"[{inst}] comprobación imposible {x['sal']}: {e}",
                        flush=True,
                    )
                anotar(
                    x["fuente"],
                    inst,
                    x["gpu"],
                    "muestra_posteriori",
                    "ok" if ok else "falla",
                    "",
                    pc if pc is not None else "",
                )
                r["comprobadas"].append(
                    {
                        "voces": x["voces"],
                        "parecido": pc,
                        "pasa": ok,
                        "primera": i == 0,
                    }
                )
                print(
                    f"[{inst}] muestra {i + 1}/{len(xs)} "
                    f"{os.path.basename(x['sal'])}: {pc} % → "
                    f"{'pasa' if ok else 'FALLA'}",
                    flush=True,
                )
                if not ok:
                    r["falla"] = True
        r["revertir"] = (
            [x["voces"] for x in xs]
            if r["falla"]
            else [x["voces"] for x in xs if not x["valida"]]
        )
        res["instancias"][inst] = r
    with open(os.path.join(DIR_VAST, "control_posteriori.json"), "w") as f:
        json.dump(res, f, ensure_ascii=False, indent=1)
    for inst, r in res["instancias"].items():
        print(
            f"{inst} ({r['gpu']}): {r['piezas']} piezas · {r['validas']} "
            f"válidas · {len(r['invalidas'])} no válidas · "
            f"{len(r['comprobadas'])} comprobadas "
            f"({', '.join(str(c['parecido']) for c in r['comprobadas'])}) "
            "· "
            f"{'FALLA: revertir todo' if r['falla'] else 'pasa'}"
        )
    return res


if __name__ == "__main__":
    a = sys.argv[1:]
    if a[:1] == ["validar"] and len(a) >= 3:
        m = validar(a[1], a[2], a[3] if len(a) > 3 else None)
        print(m or "válido")
        sys.exit(1 if m else 0)
    elif a[:1] == ["parecido"] and len(a) == 3:
        print(parecido(a[1], a[2]))
    elif a[:1] == ["posteriori"]:
        cada = int(a[a.index("--cada") + 1]) if "--cada" in a else 20
        posteriori(cada, "--sin-muestras" not in a)
    else:
        sys.exit(__doc__)
