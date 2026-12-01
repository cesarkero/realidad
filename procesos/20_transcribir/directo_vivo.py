"""Piloto de análisis EN VIVO de una emisión de radio en abierto (2026-11-13;
asistente:claude; regla:vivo-v2).

Vivo:      .venv/bin/python -I procesos/20_transcribir/directo_vivo.py --url
           URL_HLS --emisora "..." --programa "..." [--max-min 60] [--gpu 0]
Repetir:   .venv/bin/python -I procesos/20_transcribir/directo_vivo.py
           --reanalizar JSON_GRABADO [--salida X.json]   (sin audio ni GPU)
Parada:    touch fuentes/MEDIOS/vivo/PARAR   (o se agota --max-min)

Tubería: ffmpeg captura el flujo (PCM 16 kHz mono + el audio original sin
recodificar en full.ts) → ventanas de 60 s cada 52 s (solape de 8 s; cada
ventana aporta solo los segmentos de su zona central, así no hay segmentos
duplicados) → faster-whisper large-v3-turbo (mismos parámetros que
procesos/20_transcribir/transcribir.py) → frases (se unen fragmentos de < 6
palabras; una frase se «cierra» cuando acaba en puntuación final y hay al menos
2 posteriores, o una pausa larga) → reglas de modelo/ (vivo_reglas.R, que lee
los mismos CSV que R/acervo.R) con ±2 frases de contexto → JSON atómico. Ventana
deslizante de análisis: cada tanda reanaliza las frases de los últimos 120 s;
las de los últimos 60 s son «provisional»; una afirmación se actualiza o retira
por coincidencia de tiempo (±3 s) o texto, nunca se duplica. Sin diarización.
Nada de YouTube. User-Agent realidad-proyecto/0.1 (investigacion). Todo es
candidato, sin verificar. Cifras y verificación salen solo de la propia frase.
"""

import argparse, csv, glob, hashlib, json, math, os, re, shutil, signal
import subprocess, sys, threading, time, urllib.request
from collections import Counter
from datetime import datetime, timedelta
from difflib import SequenceMatcher

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
# puerto del verificador local: procesos/local.env.sh (2026-11-25)
sys.path.insert(0, os.path.join(RAIZ, "procesos"))
from local_env import local  # noqa: E402

VERIFICADOR = f"http://127.0.0.1:{local('VERIFICADOR_PUERTO', '8006')}"
UA = "realidad-proyecto/0.1 (investigacion)"
VIVO = os.path.join(RAIZ, "fuentes", "MEDIOS", "vivo")
PARAR = os.path.join(VIVO, "PARAR")
WIN, STEP = 60, 52  # ventana de audio y paso (solape 8 s)
OV = WIN - STEP
# provisional = últimos 60 s transcritos; se reanaliza lo de los últimos 120 s
PROV_S, ANAL_S = 60, 120
MIN_PAL, POSTERIORES = 6, int(os.environ.get("VIVO_POST", 2))
BPS = 32000  # bytes por segundo de PCM s16 16 kHz mono

ap = argparse.ArgumentParser()
ap.add_argument("--url")
ap.add_argument("--emisora", default="")
ap.add_argument("--programa", default="")
ap.add_argument("--max-min", type=float, default=60)
ap.add_argument("--gpu", default="0")
ap.add_argument("--id", default="")
ap.add_argument("--reanalizar")
ap.add_argument("--salida")
ap.add_argument("--sin-registrar", action="store_true")
o = ap.parse_args()
REPLAY = bool(o.reanalizar)
if not REPLAY and not o.url:
    sys.exit("falta --url o --reanalizar")
os.environ["CUDA_VISIBLE_DEVICES"] = o.gpu
os.environ.setdefault("HF_HUB_OFFLINE", "1")


def log(*a):
    print(datetime.now().strftime("%H:%M:%S"), *a, flush=True)


ahora = datetime.now()
ID = o.id or ("vivo_" + ahora.strftime("%Y%m%d_%H%M"))
DIR = os.path.join(VIVO, ID)
SALIDAS = [
    os.path.join(RAIZ, "web", "datos", "hechos", "vivo"),
    os.path.join(VIVO, "pagina"),
    os.path.join(RAIZ, "web", "_site", "datos", "hechos", "vivo"),
]
t_ini = ahora


def reloj(seg):
    return (t_ini + timedelta(seconds=seg)).strftime("%H:%M:%S")


def norm(t):
    return re.sub(r"[^a-záéíóúñü0-9 ]+", "", t.lower()).strip()


def sim(a, b):
    return SequenceMatcher(None, norm(a), norm(b)).ratio()


# correcciones de oído (modelo/transcripcion/correcciones.csv), como al publicar
CORR = []
try:
    for r in csv.DictReader(
        open(
            os.path.join(RAIZ, "modelo", "transcripcion", "correcciones.csv"),
            encoding="utf-8",
        )
    ):
        if r.get("idioma") in ("", None, "es"):
            try:
                CORR.append((re.compile(r["patron"]), r["reemplazo"]))
            except re.error:
                pass
except OSError:
    pass


def corregir(t):
    for p, rep in CORR:
        t = p.sub(rep, t)
    return t


RE_FIN = re.compile(r"[.?!…]\s*$")
RE_CORTE = re.compile(r"(?<=[.?!…])\s+(?=[A-ZÁÉÍÓÚÑ¿¡«\"])")
STOP = set(
    "el la los las de del en y a que un una es se no lo por con para al su "
    "sus más pero como ya muy si le les me mi o este esta eso son ha "
    "han hay sin sobre entre también ser tiene fue hoy aquí así nos".split()
)

estado = {
    "id": ID,
    "version_reglas": "regla:vivo-v2 (reglas de modelo/: tipo.csv, "
    "irrelevante.csv, no_comprobable.csv, publicidad.txt)",
    "emisora": o.emisora,
    "programa": o.programa,
    "url_flujo": o.url,
    "inicio": t_ini.isoformat(timespec="seconds"),
    "autor": "asistente:claude",
    "sin_verificar": True,
    "terminada": False,
    "ventana_s": WIN,
    "paso_s": STEP,
    "provisional_s": PROV_S,
    "segmentos": [],
    "frases": [],
    "afirmaciones": [],
    "repetidos": [],
    "tandas": [],
    "ajustes": {"corregidas": 0, "retiradas": 0, "fusionadas": 0, "nuevas": 0},
    "nota": "Candidato: transcripción automática sin diarización; todo sin "
    "verificar.",
}
# {t, fin, reloj, texto, prob}  (absolutos, sin solape)
SEGS = estado["segmentos"]
FRASES = []  # frases de la última montada
VER = {}
COLA_V = []
CERRADAS = set()
CERRADAS_T = []
LAT_FRASES = []
# reloj de pared del segundo 0 del audio (estimado)
T0 = [None]


# ---------- frases
def montar_frases(final=False):
    """Frases a partir de todos los segmentos (determinista). Cada una: t,
    fin, texto, cerrada."""
    if not SEGS:
        return []
    texto = ""
    marcas = []
    for s in SEGS:
        marcas.append((len(texto), s["t"], s["fin"]))
        texto += s["texto"] + " "
    partes = []
    ini = 0
    for m in RE_CORTE.finditer(texto):
        partes.append((ini, m.start()))
        ini = m.end()
    partes.append((ini, len(texto)))

    def mt(pos):  # segmento que contiene la posición
        r = marcas[0]
        for mm in marcas:
            if mm[0] <= pos:
                r = mm
        return r

    fr = []
    for a, b in partes:
        tx = texto[a:b].strip()
        if not tx:
            continue
        fr.append({"t": mt(a)[1], "fin": mt(max(a, b - 1))[2], "texto": tx})
    # unir fragmentos cortos con la frase siguiente (o con la anterior si es la
    # última)
    i = 0
    res = []
    while i < len(fr):
        f = fr[i]
        if (
            len(f["texto"].split()) < MIN_PAL
            and not f["texto"].rstrip().endswith("?")
            and i + 1 < len(fr)
        ):
            n = fr[i + 1]
            fr[i + 1] = {
                "t": f["t"],
                "fin": n["fin"],
                "texto": f["texto"] + " " + n["texto"],
            }
            i += 1
            continue
        if (
            len(f["texto"].split()) < MIN_PAL
            and res
            and i == len(fr) - 1
            and not f["texto"].rstrip().endswith("?")
        ):
            p = res[-1]
            res[-1] = {
                "t": p["t"],
                "fin": f["fin"],
                "texto": p["texto"] + " " + f["texto"],
            }
            i += 1
            continue
        res.append(f)
        i += 1
    n = len(res)
    for i, f in enumerate(res):
        post = n - 1 - i
        pausa = (res[i + 1]["t"] - f["fin"] >= 4.0) if i + 1 < n else False
        f["cerrada"] = bool(
            final
            or (RE_FIN.search(f["texto"]) and (post >= POSTERIORES or pausa))
            or len(f["texto"].split()) > 70
        )
        f["id"] = (
            f"{int(round(f['t']))}-{hashlib.md5(norm(f['texto']).encode()).hexdigest()[:6]}"
        )
    return res


# ---------- reglas (R) con contexto
def reglas(items):
    if not items:
        return {}
    os.makedirs(DIR, exist_ok=True)
    e = os.path.join(DIR, "reglas_in.json")
    s = os.path.join(DIR, "reglas_out.json")
    json.dump(items, open(e, "w", encoding="utf-8"), ensure_ascii=False)
    p = subprocess.run(
        [
            "Rscript",
            os.path.join(RAIZ, "procesos", "30_analizar", "vivo_reglas.R"),
            e,
            s,
        ],
        capture_output=True,
        text=True,
        cwd=RAIZ,
        env={**os.environ, "REALIDAD_RAIZ": RAIZ},
    )
    if p.returncode:
        log("R falló:", p.stderr[-300:])
        return {}
    return {r["id"]: r for r in json.load(open(s, encoding="utf-8"))}


# ---- verificador (VERIFICADOR_PUERTO, capas 1-4, sin modelo; asíncrono; solo
# la frase propia)
def _verificar(a):
    try:
        cuerpo = json.dumps(
            {
                "texto": a["texto"],
                "fecha": ahora.strftime("%Y-%m-%d"),
                "quien": "",
                "modelo": False,
                "capas": [1, 2, 3, 4],
                "contexto": a.get("contexto"),
            }
        ).encode()
        r = json.load(
            urllib.request.urlopen(
                urllib.request.Request(
                    VERIFICADOR + "/verificar",
                    cuerpo,
                    headers={"Content-Type": "application/json"},
                ),
                timeout=60,
            )
        )
        VER[a["id"]] = {
            "texto": a["texto"],
            **{
                k: r.get(k)
                for k in (
                    "veredicto",
                    "autor",
                    "confianza",
                    "metodo",
                    "nota",
                    "evidencia",
                )
            },
        }
    except Exception as e:
        VER[a["id"]] = {
            "texto": a["texto"],
            "veredicto": "pendiente",
            "metodo": "verificador no disponible: %s" % type(e).__name__,
        }


def _hilo_verificador():
    while True:
        if COLA_V:
            _verificar(COLA_V.pop(0))
        else:
            time.sleep(1)


def verificador_vivo():
    if REPLAY:
        return False
    try:
        return bool(
            json.load(
                urllib.request.urlopen(VERIFICADOR + "/salud", timeout=3)
            ).get("ok")
        )
    except Exception:
        return False


threading.Thread(target=_hilo_verificador, daemon=True).start()


# ---------- análisis con ventana deslizante
def analizar(T_last, final=False):
    global FRASES
    FRASES = montar_frases(final)
    estado["frases"] = [
        {
            "id": f["id"],
            "t": round(f["t"], 1),
            "reloj": reloj(f["t"]),
            "texto": f["texto"],
            "cerrada": f["cerrada"],
        }
        for f in FRASES[-400:]
    ]
    # latencia de cierre de cada frase: ahora − momento (pared) en que
    # acabó de decirse
    if T0[0]:
        for f in FRASES:
            if (
                f["cerrada"]
                and f["id"] not in CERRADAS
                and not any(abs(f["t"] - c) < 1 for c in CERRADAS_T)
            ):
                CERRADAS.add(f["id"])
                CERRADAS_T.append(f["t"])
                LAT_FRASES.append(round(time.time() - (T0[0] + f["fin"]), 1))
    lim = T_last - ANAL_S
    idx = [i for i, f in enumerate(FRASES) if f["cerrada"] and f["fin"] >= lim]
    ctx = lambda i: {
        "antes": [FRASES[j]["texto"] for j in range(max(0, i - 2), i)],
        "despues": [
            FRASES[j]["texto"] for j in range(i + 1, min(len(FRASES), i + 3))
        ],
    }
    res = reglas(
        [
            {"id": FRASES[i]["id"], "texto": FRASES[i]["texto"], **ctx(i)}
            for i in idx
        ]
    )
    nuevas = []
    for i in idx:
        f = FRASES[i]
        r = res.get(f["id"])
        if not r or not r.get("tipo"):
            continue
        nuevas.append(
            {
                "id": f["id"],
                "t": round(f["t"], 1),
                "reloj": reloj(f["t"]),
                "texto": f["texto"],
                "contexto": ctx(i),
                "tipo": r["tipo"],
                "por_contexto": bool(r.get("por_contexto")),
                "marcas": r.get("marcas"),
                "cifras": r.get("cifras"),
                "estado": r["estado"],
                "motivo": r.get("motivo"),
                "estado_contraste": "pendiente",
                "verificacion": None,
                "provisional": bool(f["fin"] > T_last - PROV_S and not final),
                "autor": "regla:vivo-v2",
                "_fin": f["fin"],
            }
        )
    ex = estado["afirmaciones"]
    aj = estado["ajustes"]
    zona = [a for a in ex if a["t"] >= lim - STEP]
    usados = set()
    for n in nuevas:
        mejor = None
        ms = 0
        for a in zona:
            if a["id"] in usados:
                continue
            s = sim(a["texto"], n["texto"])
            if abs(a["t"] - n["t"]) <= 3 or (
                s >= 0.8 and abs(a["t"] - n["t"]) <= 40
            ):
                sc = s + (1 if abs(a["t"] - n["t"]) <= 3 else 0)
                if sc > ms:
                    mejor, ms = a, sc
        fin = n.pop("_fin")
        if mejor:
            usados.add(mejor["id"])
            if (
                mejor["texto"] != n["texto"]
                or mejor["tipo"] != n["tipo"]
                or mejor["estado"] != n["estado"]
            ):
                aj["corregidas"] += 1
            # una afirmación fija no cambia de sitio ni de texto
            if mejor.get("provisional", True):
                for k in (
                    "t",
                    "reloj",
                    "texto",
                    "contexto",
                    "tipo",
                    "por_contexto",
                    "marcas",
                    "cifras",
                    "estado",
                    "motivo",
                    "provisional",
                ):
                    mejor[k] = n[k]
        else:
            n["latencia_s"] = (
                round(time.time() - (T0[0] + fin), 1) if T0[0] else None
            )
            ex.append(n)
            aj["nuevas"] += 1
            usados.add(n["id"])
    # retirar las provisionales de la zona que ya no son afirmación (se unieron
    # a otra o cambió su tipo)
    for a in list(zona):
        if a["id"] not in usados and a.get("provisional") and a["t"] >= lim:
            ex.remove(a)
            aj["retiradas"] += 1
    if final:
        for a in ex:
            a["provisional"] = False
    # sin duplicados: pares casi iguales a < 5 s se funden en el más antiguo
    ex.sort(key=lambda a: a["t"])
    i = 0
    while i < len(ex) - 1:
        a, b = ex[i], ex[i + 1]
        if abs(a["t"] - b["t"]) < 5 and sim(a["texto"], b["texto"]) > 0.85:
            ex.remove(b)
            aj["fusionadas"] += 1
            continue
        i += 1
    for a in ex:
        if (
            a["tipo"] == "dato"
            and a["estado"] == "pendiente"
            and not a.get("provisional")
        ):
            v = VER.get(a["id"])
            if (
                (not v or v["texto"] != a["texto"])
                and a["id"] not in [c["id"] for c in COLA_V]
                and verificador_vivo()
            ):
                COLA_V.append(a)


def control():
    ids = [a["id"] for a in estado["afirmaciones"]]
    rep = len(ids) - len(set(ids))
    ex = sorted(estado["afirmaciones"], key=lambda a: a["t"])
    pares = 0
    for i in range(len(ex)):
        for j in range(i + 1, len(ex)):
            if ex[j]["t"] - ex[i]["t"] >= 5:
                break
            if sim(ex[i]["texto"], ex[j]["texto"]) > 0.85:
                pares += 1
    segdup = len(SEGS) - len(set((s["t"], s["texto"]) for s in SEGS))
    return {
        "ids_repetidos": rep,
        "pares_casi_iguales_menos_5s": pares,
        "segmentos_duplicados": segdup,
        "ok": rep == 0 and pares == 0 and segdup == 0,
    }


def repetidos():
    c = Counter()
    tri = Counter()
    for a in estado["afirmaciones"]:
        if a["estado"] == "descartada":
            continue
        if a.get("marcas") and a["tipo"] in ("mensaje", "propuesta"):
            for m in a["marcas"].split("; "):
                c[(a["tipo"], m.strip())] += 1
    for f in FRASES:
        w = re.findall(r"[a-záéíóúñü]+", f["texto"].lower())
        for i in range(len(w) - 2):
            g = w[i : i + 3]
            if sum(1 for x in g if x not in STOP and len(x) > 3) >= 2:
                tri[" ".join(g)] += 1
    out = [
        {"clave": k[1], "tipo": "marca de " + k[0], "n": n}
        for k, n in c.items()
        if n >= 2
    ]
    out += [
        {"clave": k, "tipo": "expresión repetida", "n": n}
        for k, n in tri.items()
        if n >= 3
    ]
    return sorted(out, key=lambda x: -x["n"])[:25]


def escribir(ruta_extra=None):
    for a in estado["afirmaciones"]:
        v = VER.get(a["id"])
        if v and v["texto"] == a["texto"]:
            a["verificacion"] = {
                k: v.get(k)
                for k in (
                    "veredicto",
                    "autor",
                    "confianza",
                    "metodo",
                    "nota",
                    "evidencia",
                )
            }
            a["estado_contraste"] = v.get("veredicto") or "pendiente"
    estado["repetidos"] = repetidos()
    ac = estado["afirmaciones"]
    vivas = [a for a in ac if a["estado"] != "descartada"]
    estado["resumen"] = {
        "frases": len(FRASES),
        "afirmaciones": len(ac),
        "por_tipo": dict(Counter(a["tipo"] for a in vivas)),
        "descartadas": len(ac) - len(vivas),
        "provisionales": sum(1 for a in ac if a.get("provisional")),
        "veredictos": dict(
            Counter(
                a["estado_contraste"]
                for a in ac
                if a["tipo"] == "dato" and a["estado"] == "pendiente"
            )
        ),
    }
    ret = [t["retraso_s"] for t in estado["tandas"]]
    if ret:
        estado["resumen"]["retraso_ventana_medio_s"] = round(
            sum(ret) / len(ret), 1
        )
        estado["resumen"]["retraso_ventana_max_s"] = max(ret)
    lat = [a["latencia_s"] for a in ac if a.get("latencia_s") is not None]
    if lat:
        estado["resumen"]["latencia_frase_media_s"] = round(
            sum(lat) / len(lat), 1
        )
        estado["resumen"]["latencia_frase_max_s"] = max(lat)
    if LAT_FRASES:
        estado["resumen"]["latencia_cierre_frase_media_s"] = round(
            sum(LAT_FRASES) / len(LAT_FRASES), 1
        )
        estado["resumen"]["latencia_cierre_frase_max_s"] = max(LAT_FRASES)
    estado["control"] = control()
    estado["actualizado"] = datetime.now().isoformat(timespec="seconds")
    txt = json.dumps(estado, ensure_ascii=False)
    act = json.dumps({"id": ID, "actualizado": estado["actualizado"]})
    if ruta_extra:
        open(ruta_extra, "w", encoding="utf-8").write(txt)
        return
    for d in SALIDAS:
        # un render de Quarto puede vaciar web/_site: se recrea y
        # nunca se cae la captura
        try:
            os.makedirs(d, exist_ok=True)
            for nombre, contenido in (
                (f"{ID}.json", txt),
                ("actual.json", act),
            ):
                tmp = os.path.join(d, f".{nombre}.tmp")
                open(tmp, "w", encoding="utf-8").write(contenido)
                os.replace(tmp, os.path.join(d, nombre))
        except OSError as e:
            log("no se pudo escribir en", d, e)


def gpu_estado():
    try:
        s = (
            subprocess.run(
                [
                    "nvidia-smi",
                    "--query-gpu=index,memory.used,utilization.gpu",
                    "--format=csv,noheader,nounits",
                ],
                capture_output=True,
                text=True,
                timeout=10,
            )
            .stdout.strip()
            .splitlines()
        )
        for l in s:
            i, m, u = [x.strip() for x in l.split(",")]
            if i == o.gpu:
                return {"mem_mib": int(m), "util": int(u)}
    except Exception:
        pass
    return {}


# ====================================================  REPETIR sobre lo grabado
if REPLAY:
    d = json.load(open(o.reanalizar, encoding="utf-8"))
    segs = d["segmentos"]
    t_ini = datetime.fromisoformat(d["inicio"])
    estado.update(
        {"emisora": d.get("emisora", ""), "programa": d.get("programa", "")}
    )
    ID = ID + "_repetido"
    estado["id"] = ID
    for i, s in enumerate(segs):
        fin = (
            segs[i + 1]["t"]
            if i + 1 < len(segs) and segs[i + 1]["t"] - s["t"] < 12
            else s["t"] + 4
        )
        SEGS.append(
            {
                "t": s["t"],
                "fin": fin,
                "reloj": s["reloj"],
                "texto": s["texto"],
                "prob": s.get("prob"),
            }
        )
        # una «tanda» cada ~8 segmentos (~una ventana)
        if (i + 1) % 8 == 0 or i == len(segs) - 1:
            analizar(fin, final=(i == len(segs) - 1))
    escribir(o.salida or os.path.join(VIVO, ID + ".json"))
    log(
        "repetido:",
        json.dumps(estado["resumen"], ensure_ascii=False),
        json.dumps(estado["ajustes"]),
        json.dumps(estado["control"]),
    )
    sys.exit(0)

# =====================================================================  VIVO
os.makedirs(DIR, exist_ok=True)
for d_ in SALIDAS:
    os.makedirs(d_, exist_ok=True)
PCM = os.path.join(DIR, "pcm.raw")
ffmpeg = subprocess.Popen(
    [
        "ffmpeg",
        "-nostdin",
        "-loglevel",
        "warning",
        "-user_agent",
        UA,
        "-reconnect",
        "1",
        "-reconnect_streamed",
        "1",
        "-reconnect_delay_max",
        "5",
        "-i",
        o.url,
        "-map",
        "0:a:0",
        "-ar",
        "16000",
        "-ac",
        "1",
        "-f",
        "s16le",
        PCM,
        "-map",
        "0:a:0",
        "-c:a",
        "copy",
        "-f",
        "mpegts",
        os.path.join(DIR, "full.ts"),
    ],
    stdout=subprocess.DEVNULL,
    stderr=open(os.path.join(DIR, "ffmpeg.log"), "w"),
)
t_ini = datetime.now()
t_fin_max = time.time() + o.max_min * 60
log("captura iniciada", ID, o.url)

import numpy as np
from faster_whisper import WhisperModel

modelo = WhisperModel("large-v3-turbo", device="cuda", compute_type="float16")
log("modelo cargado en GPU", o.gpu)


def procesar_ventana(k, final, size):
    ks = k * STEP
    n_ini = int(ks * 16000)
    n = int(min(WIN * 16000, size // 2 - n_ini))
    if n < 16000 * 2:
        return
    audio = (
        np.fromfile(PCM, dtype=np.int16, count=n, offset=n_ini * 2).astype(
            np.float32
        )
        / 32768.0
    )
    # reloj de pared del final de este audio
    t_pared_fin = os.path.getmtime(PCM) - (size - (ks + n / 16000) * BPS) / BPS
    T0[0] = t_pared_fin - (ks + n / 16000)
    t0 = time.time()
    segs, info = modelo.transcribe(
        audio,
        language="es",
        vad_filter=True,
        beam_size=1,
        condition_on_previous_text=False,
    )
    segs = list(segs)
    t1 = time.time()
    lo = 0 if k == 0 else ks + OV / 2
    hi = float("inf") if final else ks + WIN - OV / 2
    n_seg = 0
    for s in segs:
        a = ks + s.start
        if not (lo <= a < hi):
            continue
        p = math.exp(s.avg_logprob)
        if p < 0.3 or (s.end - s.start) < 0.2:
            continue
        SEGS.append(
            {
                "t": round(a, 2),
                "fin": round(ks + s.end, 2),
                "reloj": reloj(a),
                "texto": corregir(s.text.strip()),
                "prob": round(p, 3),
            }
        )
        n_seg += 1
    T_last = SEGS[-1]["fin"] if SEGS else ks
    analizar(T_last, final=final)
    t2 = time.time()
    estado["tandas"].append(
        {
            "n": k,
            "audio_s": round(n / 16000, 1),
            "segmentos": n_seg,
            "asr_s": round(t1 - t0, 2),
            "reglas_s": round(t2 - t1, 2),
            "retraso_s": round(t2 - t_pared_fin, 1),
            "gpu": gpu_estado(),
        }
    )
    escribir()
    estado["tandas"][-1]["retraso_s"] = round(time.time() - t_pared_fin, 1)
    log(
        f"ventana {k}: asr {t1 - t0:.1f}s reglas {t2 - t1:.1f}s retraso "
        f"{time.time() - t_pared_fin:.1f}s segs {n_seg} "
        f"afirm {len(estado['afirmaciones'])} ajustes {estado['ajustes']} "
        f"control {estado['control']['ok']}"
    )


k = 0
parar = False
while True:
    if (
        os.path.exists(PARAR)
        or time.time() > t_fin_max
        or ffmpeg.poll() is not None
    ):
        if not parar:
            parar = True
            log("parando captura")
            if ffmpeg.poll() is None:
                ffmpeg.send_signal(signal.SIGINT)
                try:
                    ffmpeg.wait(timeout=20)
                except subprocess.TimeoutExpired:
                    ffmpeg.kill()
    size = os.path.getsize(PCM) if os.path.exists(PCM) else 0
    acabada = ffmpeg.poll() is not None
    if size >= (k * STEP + WIN) * BPS:
        procesar_ventana(k, False, size)
        k += 1
        continue
    if acabada:
        if size // 2 > k * STEP * 16000 + 32000:
            procesar_ventana(k, True, size)
        else:
            # cierra lo pendiente
            analizar(SEGS[-1]["fin"] if SEGS else 0, final=True)
        break
    time.sleep(2)

for _ in range(60):  # deja acabar las verificaciones en cola
    if not COLA_V:
        break
    time.sleep(2)
time.sleep(3)
estado["terminada"] = True
full = os.path.join(DIR, "full.ts")
if os.path.exists(full):
    h = hashlib.sha256()
    with open(full, "rb") as f:
        for b in iter(lambda: f.read(1 << 20), b""):
            h.update(b)
    dur = subprocess.run(
        [
            "ffprobe",
            "-v",
            "error",
            "-show_entries",
            "format=duration",
            "-of",
            "csv=p=0",
            full,
        ],
        capture_output=True,
        text=True,
    ).stdout.strip()
    estado["audio"] = {
        "archivo": os.path.relpath(full, RAIZ),
        "sha256": h.hexdigest(),
        "bytes": os.path.getsize(full),
        "duracion_s": float(dur or 0),
    }
    if os.path.exists(PCM):
        os.remove(PCM)
escribir()
shutil.copy(
    os.path.join(SALIDAS[0], f"{ID}.json"), os.path.join(DIR, f"{ID}.json")
)
log("terminado", estado.get("audio"))
# 2026-11-13: el directo terminado pasa a ser contenido normal (fuente + pieza
# para la cola de medios; procesos/20_transcribir/directo_registrar.py)
if estado.get("audio") and not REPLAY and not o.sin_registrar:
    try:
        sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
        import directo_registrar

        pid, url_p, nueva = directo_registrar.registrar(ID)
        estado["pieza"], estado["url"] = pid, url_p
        escribir()
        shutil.copy(
            os.path.join(SALIDAS[0], f"{ID}.json"),
            os.path.join(DIR, f"{ID}.json"),
        )
        log("registrado en la base:", pid, "nueva" if nueva else "ya estaba")
    # un fallo de la base nunca tumba el archivo del directo
    except BaseException as e:
        log("no se registró en la base:", e)
