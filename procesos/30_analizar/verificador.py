#!/usr/bin/env python3 -I
"""Verificador local de afirmaciones (servicio en 127.0.0.1:VERIFICADOR_PUERTO,
solo local, nunca se publica).

Entrada:  POST /verificar con Content-Type: application/json (hasta 64 KB)
          {"texto": "...", "fecha": "2026-11-13", "quien": "...",
           "contexto": "...", "modelo": false, "capas": [1,2,3,4,5]}
Salida:   veredicto candidato (coincide | no_coincide | matiz | no_comprobable
          | pendiente), evidencia con fuente y enlace, método, confianza y
          autor. SIEMPRE «sin verificar».
Además:   GET /salud (estado) y GET / (página de prueba). Solo atiende con
          Host = 127.0.0.1:PUERTO o localhost:PUERTO (contra el «DNS
          rebinding»); /verificar solo por POST en JSON, que una web ajena no
          puede enviar sin permiso del servidor (2026-11-30).

Capas, de más barata y fiable a menos (se para en la primera que da veredicto
con regla fija):
  1  reglas de contraste con series oficiales (R/verificador.R → las mismas
     reglas de la cola; autor regla:<serie>-vN)
  2  memoria: afirmación casi igual (embeddings e5-small) y MISMAS cifras ya
     contrastada → se hereda con enlace
  3  bibliografía y acervo: pasajes de documentos archivados que contienen la
     cifra (embeddings) + fuentes sugeridas por indicador
  4  verificaciones ya publicadas por verificadores (Maldita, Newtral, EFE
     Verifica, Verificat): FUENTE SECUNDARIA
  5  modelo local abierto (Ollama) que solo juzga si la evidencia recuperada
     apoya, contradice o no basta; jamás sin evidencia
Sin LLM en 1-4. La API de Anthropic no se usa aquí.

Unidad realidad-verificador. Arrancar: bash
procesos/90_mantener/arrancar_systemd.sh verificador · Parar: systemctl --user
stop realidad-verificador"""

import csv, hashlib, json, math, os, re, sqlite3, subprocess, sys, threading
import time
from datetime import datetime, timedelta
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import urlparse

RAIZ = os.path.abspath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
DIR = os.path.join(RAIZ, "data/verificador")
DB = os.path.join(RAIZ, "data/realidad.sqlite")
# puerto de este equipo: procesos/local.env.sh (el entorno manda; 2026-11-25)
sys.path.insert(0, os.path.join(RAIZ, "procesos"))
from local_env import local  # noqa: E402

PUERTO = int(local("VERIFICADOR_PUERTO", "8006"))
VERSION = "verificador-v1"
os.makedirs(DIR, exist_ok=True)
sys.path.insert(0, os.path.join(RAIZ, "procesos", "30_analizar"))

# ------------------------------------------------------------------- utilidades
NUM = re.compile(r"\d[\d.,]*\d|\d")


def numeros(txt):
    """Cifras significativas normalizadas (sin años sueltos): '750.000' →
    '750000', '10,18' → '10.18'. «22,7 millones» añade 22700000."""
    out = set()
    for m in NUM.finditer(txt or ""):
        t = m.group(0)
        if re.fullmatch(r"\d{1,3}(\.\d{3})+", t):
            v = t.replace(".", "")
        elif re.fullmatch(r"\d+,\d+", t):
            v = t.replace(",", ".")
        elif re.fullmatch(r"\d+\.\d{1,2}", t):
            v = t
        else:
            v = t.replace(".", "").replace(",", ".")
        resto = txt[m.end() : m.end() + 12].lower()
        if re.fullmatch(r"(19|20)\d\d", v) and not re.match(
            r"\s*(%|por ciento|euros|millones)", resto
        ):
            continue
        sig = (
            len(v.replace(".", "")) >= 3
            or "." in v
            or re.match(r"\s*(%|por ciento)", resto)
        )
        if not sig:
            continue
        out.add(v)
        try:
            f = float(v)
            if re.match(r"\s*millones", resto):
                out.add(str(int(round(f * 1e6))))
            elif re.match(r"\s*mil\b", resto):
                out.add(str(int(round(f * 1e3))))
        except ValueError:
            pass
    return out


def palabras(txt):
    """Palabras con contenido (≥5 letras, sin tildes ni mayúsculas) para
    exigir solape léxico además de la similitud de embeddings."""
    import unicodedata

    t = unicodedata.normalize("NFD", (txt or "").lower())
    t = "".join(c for c in t if unicodedata.category(c) != "Mn")
    return {
        w
        for w in re.findall(r"[a-z]{5,}", t)
        if w
        not in {
            "habia",
            "tiene",
            "tienen",
            "hemos",
            "estan",
            "estas",
            "entre",
            "desde",
            "sobre",
            "porque",
            "cuando",
            "hasta",
            "donde",
            "aunque",
            "ahora",
            "todos",
            "todas",
            "mismo",
            "dicho",
            "cuenta",
            "pueden",
            "podemos",
            "tambien",
            "ademas",
        }
    }


def sha(s):
    return hashlib.sha256(s.encode()).hexdigest()


def ahora():
    return datetime.now().isoformat(timespec="seconds")


# --------------------------------------------------- embeddings (e5-small, CPU)
class Emb:
    def __init__(self):
        self.lock = threading.Lock()
        self.tk = self.m = None
        self.cache_f = os.path.join(DIR, "emb_cache.npz")
        self.cache = None

    def _carga(self):
        import numpy as np, torch
        from transformers import AutoTokenizer, AutoModel

        torch.set_num_threads(2)
        self.tk = AutoTokenizer.from_pretrained(
            "intfloat/multilingual-e5-small", local_files_only=True
        )
        self.m = AutoModel.from_pretrained(
            "intfloat/multilingual-e5-small", local_files_only=True
        ).eval()
        self.cache = (
            dict(np.load(self.cache_f, allow_pickle=True)["c"].item())
            if os.path.exists(self.cache_f)
            else {}
        )

    def __call__(self, textos, prefijo="query: "):
        import numpy as np, torch

        with self.lock:
            if self.m is None:
                self._carga()
            claves = [
                hashlib.md5((prefijo + t).encode()).hexdigest() for t in textos
            ]
            falta = [i for i, k in enumerate(claves) if k not in self.cache]
            for j in range(0, len(falta), 32):
                idx = falta[j : j + 32]
                b = self.tk(
                    [prefijo + textos[i] for i in idx],
                    padding=True,
                    truncation=True,
                    max_length=128,
                    return_tensors="pt",
                )
                with torch.no_grad():
                    o = self.m(**b).last_hidden_state
                mk = b["attention_mask"].unsqueeze(-1)
                v = torch.nn.functional.normalize(
                    (o * mk).sum(1) / mk.sum(1), dim=1
                ).numpy()
                for i, vi in zip(idx, v):
                    self.cache[claves[i]] = vi
            if falta and len(falta) > 5:
                np.savez(self.cache_f, c=np.array(self.cache, dtype=object))
            return np.stack([self.cache[k] for k in claves])


EMB = Emb()


# --------------------------------- capa 1: reglas en R (trabajador persistente)
class TrabajadorR:
    def __init__(self):
        self.p = None
        self.lock = threading.Lock()

    def _arranca(self):
        self.p = subprocess.Popen(
            [
                "Rscript",
                "-e",
                "suppressMessages(devtools::load_all(quiet=TRUE)); "
                "vf_trabajador()",
            ],
            cwd=RAIZ,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=open(os.path.join(DIR, "r_trabajador.log"), "a"),
            text=True,
            bufsize=1,
        )
        while True:
            l = self.p.stdout.readline()
            if not l or l.startswith("@@"):
                break

    def consulta(self, texto, fecha, quien, espera=240):
        with self.lock:
            if self.p is None or self.p.poll() is not None:
                self._arranca()
            self.p.stdin.write(
                json.dumps(
                    {"texto": texto, "fecha": fecha, "quien": quien},
                    ensure_ascii=False,
                )
                + "\n"
            )
            self.p.stdin.flush()
            res = {}

            def lee():
                while True:
                    l = self.p.stdout.readline()
                    if not l:
                        res["x"] = {
                            "estado": "pendiente",
                            "error": "trabajador R cerrado",
                        }
                        return
                    if l.startswith("@@"):
                        res["x"] = json.loads(l[2:])
                        return

            t = threading.Thread(target=lee, daemon=True)
            t.start()
            t.join(espera)
            if "x" not in res:
                self.p.kill()
                self.p = None
                return {
                    "estado": "pendiente",
                    "error": f"las reglas tardaron más de {espera} s",
                }
            return res["x"]


R = TrabajadorR()


# ------------------------------------------------------------ datos compartidos
def db_ro():
    c = sqlite3.connect(f"file:{DB}?mode=ro", uri=True, timeout=300)
    c.execute("PRAGMA busy_timeout=300000")
    return c


def leer_csv(ruta):
    with open(os.path.join(RAIZ, ruta), encoding="utf-8") as f:
        return list(csv.DictReader(f))


# -------------------------------------------------------------- capa 2: memoria
class Memoria:
    def __init__(self):
        self.lock = threading.Lock()
        self.items = []
        self.V = None
        self.t = 0

    def _carga(self):
        import numpy as np

        c = db_ro()
        filas = c.execute("""SELECT a.literal, a.estado, a.contrastado_por,
                             a.nota_contraste, a.verificado_por, d.url,
                             d.titulo, f.sha256
                             FROM afirmacion a LEFT JOIN acervo_documento d
                             ON d.id = a.documento_id LEFT JOIN fuente f
                             ON f.id = d.fuente_id
                             WHERE a.tipo = 'dato'
                             AND a.estado IN ('coincide','no_coincide','otra_magnitud','sin_dato_oficial')
                              AND a.contrastado_por IS NOT NULL
                              AND a.contrastado_por NOT LIKE '%-ficha-v1' """).fetchall()
        c.close()
        vistos, items = set(), []
        for lit, est, aut, nota, ver, url, tit, h in filas:
            k = re.sub(r"\W+", " ", lit.lower()).strip()
            if k in vistos:
                continue
            vistos.add(k)
            items.append(
                dict(
                    texto=lit,
                    estado=est,
                    autor=aut,
                    nota=nota,
                    verificado_por=ver,
                    url=url,
                    titulo=tit,
                    sha256=h,
                    nums=numeros(lit),
                )
            )
        hist = os.path.join(DIR, "historial.jsonl")
        if os.path.exists(hist):
            for l in open(hist, encoding="utf-8"):
                x = json.loads(l)
                if x.get("capa") == 1 and x.get("estado") in (
                    "coincide",
                    "no_coincide",
                    "otra_magnitud",
                ):
                    k = re.sub(r"\W+", " ", x["texto"].lower()).strip()
                    if k in vistos:
                        continue
                    vistos.add(k)
                    items.append(
                        dict(
                            texto=x["texto"],
                            estado=x["estado"],
                            autor=x["autor"],
                            nota=x.get("nota"),
                            verificado_por=None,
                            url=(x.get("documento") or {}).get("url"),
                            titulo=(x.get("documento") or {}).get("titulo"),
                            sha256=(x.get("documento") or {}).get("sha256"),
                            nums=numeros(x["texto"]),
                        )
                    )
        self.items = items
        self.V = EMB([i["texto"] for i in items]) if items else None
        self.t = time.time()

    def buscar(self, texto, umbral=0.92):
        with self.lock:
            if self.V is None or time.time() - self.t > 3600:
                self._carga()
            if self.V is None:
                return []
            import numpy as np

            q = EMB([texto])[0]
            s = self.V @ q
            nq = numeros(texto)
            out = []
            for i in np.argsort(-s)[:3]:
                it = self.items[i]
                out.append(
                    dict(
                        it,
                        similitud=round(float(s[i]), 3),
                        mismas_cifras=(it["nums"] == nq and len(nq) > 0),
                    )
                )
            return out


MEM = Memoria()


# ------------------------------------------------ capa 3: bibliografía y acervo
class Pasajes:
    def __init__(self):
        self.lock = threading.Lock()
        self.P = []
        self.t = 0

    def _texto(self, ruta):
        if ruta.endswith(".pdf"):
            return subprocess.run(
                ["pdftotext", "-layout", ruta, "-"],
                capture_output=True,
                text=True,
                timeout=120,
            ).stdout
        x = open(ruta, encoding="utf-8", errors="ignore").read()
        x = re.sub(r"<(script|style)[^>]*>.*?</\1>", " ", x, flags=re.S)
        return re.sub(r"<[^>]+>", "\n", x)

    def _carga(self):
        import html

        c = db_ro()
        docs = c.execute("""SELECT d.titulo, d.organismo, d.url, d.pagina,
                            f.ruta_archivo, f.sha256 FROM acervo_documento d
                            JOIN fuente f ON f.id = d.fuente_id
                            WHERE f.ruta_archivo LIKE '%.html'
                            OR f.ruta_archivo LIKE '%.pdf'
                            OR f.ruta_archivo LIKE '%.txt'""").fetchall()
        c.close()
        P = []
        for tit, org, url, pag, ruta, h in docs:
            if not ruta or not os.path.exists(ruta):
                continue
            try:
                t = html.unescape(self._texto(ruta))
            except Exception:
                continue
            t = re.sub(r"[ \t ]+", " ", t)
            for blk in re.split(r"\n\s*\n|\n(?=[A-Z0-9ÁÉÍÓÚ])", t):
                b = re.sub(r"\s+", " ", blk).strip()
                if 60 <= len(b) <= 1200:
                    n = numeros(b)
                    if n:
                        P.append(
                            dict(
                                texto=b,
                                nums=n,
                                titulo=tit,
                                organismo=org,
                                url=pag or url,
                                sha256=h,
                            )
                        )
        self.P = P
        self.t = time.time()

    def buscar(self, texto, k=3):
        with self.lock:
            if not self.P or time.time() - self.t > 86400:
                self._carga()
            nq = numeros(texto)
            if not nq:
                return []
            cand = [p for p in self.P if p["nums"] & nq][:300]
            if not cand:
                return []
            import numpy as np

            s = (
                EMB([p["texto"] for p in cand], prefijo="passage: ")
                @ EMB([texto])[0]
            )
            out = []
            for i in np.argsort(-s)[:k]:
                p = cand[i]
                out.append(
                    dict(
                        p,
                        similitud=round(float(s[i]), 3),
                        cifras_comunes=sorted(p["nums"] & nq),
                    )
                )
            return out


PAS = Pasajes()


def fuentes_sugeridas(indicador, serie_csv):
    if not indicador:
        return []
    claves = set()
    for r in leer_csv("modelo/afirmaciones/indicadores.csv"):
        if r["indicador"] == indicador:
            claves |= set(filter(None, (r.get("serie") or "").split(";")))
    S = {r["clave"]: r for r in leer_csv("modelo/fuentes/series.csv")}
    return [
        dict(
            clave=k,
            organismo=S[k]["organismo"],
            serie=S[k]["serie"],
            url=S[k]["url"],
        )
        for k in sorted(claves)
        if k in S
    ]


# -------------------------------------------- capa 4: verificaciones publicadas
class Verificaciones:
    def __init__(self):
        self.lock = threading.Lock()
        self.items = []
        self.V = None
        self.n = 0

    def buscar(self, texto, k=3):
        with self.lock:
            f = os.path.join(DIR, "verificaciones.jsonl")
            if not os.path.exists(f):
                return []
            n = os.path.getsize(f)
            if n != self.n:
                self.items = [json.loads(l) for l in open(f, encoding="utf-8")]
                self.V = EMB(
                    [
                        (i["titulo"] + ". " + i.get("resumen", ""))[:400]
                        for i in self.items
                    ],
                    prefijo="passage: ",
                )
                self.n = n
            if self.V is None or not len(self.items):
                return []
            import numpy as np

            s = self.V @ EMB([texto])[0]
            nq = numeros(texto)
            return [
                dict(
                    self.items[i],
                    similitud=round(float(s[i]), 3),
                    cifras_comunes=sorted(
                        numeros(
                            self.items[i]["titulo"]
                            + " "
                            + self.items[i].get("resumen", "")
                        )
                        & nq
                    ),
                )
                for i in np.argsort(-s)[:k]
            ]


VER = Verificaciones()


def bucle_indice():
    # 2026-11-24 (ronda 5): la pasada está en R (R/verificador_indice.R). Al
    # arrancar espera a que se cumplan 6 h desde la última (manifiestos de
    # fuentes/VERIFICADORES), para no adelantar la siguiente al reiniciar.
    import glob

    mf = glob.glob(
        os.path.join(RAIZ, "fuentes/VERIFICADORES/*/manifiesto_sha256.json")
    )
    espera = (
        max((os.path.getmtime(f) for f in mf), default=0)
        + 6 * 3600
        - time.time()
    )
    if espera > 0:
        time.sleep(espera)
    while True:
        try:
            r = subprocess.run(
                [
                    "Rscript",
                    "procesos/30_analizar/verificador_indice.R",
                    "--silencio",
                ],
                cwd=RAIZ,
                capture_output=True,
                text=True,
                timeout=1800,
            )
            if r.returncode or r.stderr.strip():
                print(
                    "índice de verificaciones:",
                    r.stderr.strip()[-2000:],
                    file=sys.stderr,
                )
        except Exception as e:
            print("índice de verificaciones:", e, file=sys.stderr)
        time.sleep(6 * 3600)


# ------------------------------------------------ capa 5: modelo local (Ollama)
def capa5(texto, evidencias, modelo="qwen3:8b"):
    import urllib.request

    ev = "\n".join(
        f"[{i + 1}] ({e['tipo']}; {e['fuente']}) {e['texto'][:500]}"
        for i, e in enumerate(evidencias)
    )
    prompt = (
        "Eres un comprobador de datos. Decide SOLO con la evidencia "
        "numerada; si no basta, di no_basta. No uses conocimiento "
        "propio.\n"
        "Criterio de redondeo del proyecto: una cifra exacta debe coincidir "
        "(±1 %); una cifra redonda («80.000», «dos millones») vale con "
        "±5 %; "
        "con «casi», «unos», «cerca de», «en torno a» vale con ±10 %; «más "
        "de/menos de» es una desigualdad. Dentro de ese margen, "
        "apoya.\n"
        f"AFIRMACIÓN: {texto}\nEVIDENCIA:\n{ev}\n"
        'Responde en JSON: {"relacion":"apoya|contradice|no_basta",'
        '"evidencia":<número>,"motivo":"una frase"}'
    )
    body = json.dumps(
        {
            "model": modelo,
            "messages": [{"role": "user", "content": prompt}],
            "stream": False,
            "think": False,
            "format": "json",
            "keep_alive": "15s",
            "options": {"temperature": 0},
        }
    ).encode()
    # 2026-11-23 (usuario): «15s» en vez de «2m»: el modelo (~10 GB) sigue
    # cargado entre consultas seguidas y se libera al acabar la tanda, para no
    # dejar sin memoria a las voces (pyannote) en la GPU.
    r = urllib.request.Request(
        "http://127.0.0.1:11434/api/chat",
        data=body,
        headers={"Content-Type": "application/json"},
    )
    with urllib.request.urlopen(r, timeout=180) as f:
        return json.loads(json.loads(f.read())["message"]["content"])


# ----------------------------------------------------------------- orquestación
ESTADO_A_VEREDICTO = {
    "coincide": "coincide",
    "no_coincide": "no_coincide",
    "otra_magnitud": "matiz",
    "sin_dato_oficial": "no_comprobable",
    "no_comprobable": "no_comprobable",
    "pendiente": "pendiente",
}


def verificar(q):
    texto = (q.get("texto") or "").strip()
    fecha = (q.get("fecha") or datetime.now().strftime("%Y-%m-%d"))[:10]
    quien = q.get("quien")
    capas = set(q.get("capas") or [1, 2, 3, 4])
    usar_modelo = bool(q.get("modelo")) or 5 in capas
    t0 = time.time()
    out = dict(
        id="vf_" + sha(texto + fecha)[:12],
        texto=texto,
        fecha=fecha,
        quien=quien,
        version=VERSION,
        generado=ahora(),
        veredicto="pendiente",
        autor=None,
        confianza=None,
        metodo=None,
        capa=None,
        nota=None,
        evidencia=[],
        capas={},
        estado_verificacion="sin verificar",
        verificado_por=None,
    )
    if len(texto) < 15:
        out.update(
            veredicto="no_comprobable",
            metodo="texto demasiado corto",
            autor=f"regla:{VERSION}",
            confianza="alta",
        )
        return out

    def cierra(
        capa, estado, autor, nota, doc=None, confianza=None, metodo=None
    ):
        out.update(
            veredicto=ESTADO_A_VEREDICTO.get(estado, "pendiente"),
            autor=autor,
            nota=nota,
            capa=capa,
            confianza=confianza,
            metodo=metodo,
        )
        if doc:
            out["evidencia"].insert(
                0,
                dict(
                    tipo="serie_oficial",
                    fuente=doc.get("titulo"),
                    organismo=doc.get("organismo"),
                    url=doc.get("pagina") or doc.get("url"),
                    url_descarga=doc.get("url"),
                    sha256=doc.get("sha256"),
                    texto=nota,
                ),
            )

    # capa 1
    if 1 in capas:
        r1 = R.consulta(texto, fecha, quien)
        out["capas"]["1"] = {
            k: r1.get(k)
            for k in ("estado", "autor", "indicador", "segundos", "error")
        }
        out["indicador"] = r1.get("indicador")
        if r1.get("estado") not in (None, "pendiente") and r1.get("autor"):
            conf = "alta" if r1["estado"] == "coincide" else "media"
            cierra(
                1,
                r1["estado"],
                r1["autor"],
                r1.get("nota"),
                r1.get("documento"),
                conf,
                "regla fija y pública sobre serie oficial archivada "
                "(tolerancia y periodo en la nota)",
            )
            # memoria de capa 1 para capa 2 futura
            with open(
                os.path.join(DIR, "historial.jsonl"), "a", encoding="utf-8"
            ) as h:
                h.write(
                    json.dumps(
                        dict(
                            capa=1,
                            texto=texto,
                            fecha=fecha,
                            estado=r1["estado"],
                            autor=r1["autor"],
                            nota=r1.get("nota"),
                            documento=r1.get("documento"),
                        ),
                        ensure_ascii=False,
                    )
                    + "\n"
                )
            out["segundos"] = round(time.time() - t0, 1)
            return out
    # capa 2
    if 2 in capas:
        m = MEM.buscar(texto)
        out["capas"]["2"] = [
            {
                k: x[k]
                for k in (
                    "similitud",
                    "mismas_cifras",
                    "estado",
                    "autor",
                    "texto",
                )
            }
            for x in m
        ]
        if m and m[0]["similitud"] >= 0.92 and m[0]["mismas_cifras"]:
            x = m[0]
            cierra(
                2,
                x["estado"],
                x["autor"],
                "Misma afirmación ya contrastada (similitud "
                f"{x['similitud']}, mismas cifras): "
                f"«{x['texto'][:160]}». {x['nota'] or ''}",
                dict(titulo=x["titulo"], url=x["url"], sha256=x["sha256"])
                if x["url"]
                else None,
                "media" if x["autor"].startswith("regla:") else "baja",
                "memoria: afirmación casi idéntica con las mismas cifras; "
                "hereda el veredicto previo",
            )
            out["evidencia"].append(
                dict(
                    tipo="memoria",
                    fuente="contraste previo",
                    texto=x["texto"],
                    similitud=x["similitud"],
                    autor_previo=x["autor"],
                    verificado_por_previo=x["verificado_por"],
                )
            )
            out["segundos"] = round(time.time() - t0, 1)
            return out
    # capas 3 y 4: evidencia
    ev = []
    if 3 in capas:
        p = PAS.buscar(texto)
        out["capas"]["3"] = [
            {k: x[k] for k in ("similitud", "cifras_comunes", "titulo", "url")}
            for x in p
        ]
        for x in p:
            if (
                x["similitud"] >= 0.80
                and len(palabras(texto) & palabras(x["texto"])) >= 2
            ):
                ev.append(
                    dict(
                        tipo="pasaje_acervo",
                        fuente=x["titulo"],
                        organismo=x["organismo"],
                        url=x["url"],
                        sha256=x["sha256"],
                        texto=x["texto"],
                        similitud=x["similitud"],
                        cifras_comunes=x["cifras_comunes"],
                    )
                )
        out["fuentes_sugeridas"] = fuentes_sugeridas(out.get("indicador"), None)
    if 4 in capas:
        v = VER.buscar(texto)
        out["capas"]["4"] = [
            {k: x[k] for k in ("similitud", "medio", "titulo", "enlace")}
            for x in v
        ]
        for x in v:
            if x["similitud"] >= 0.86 and (
                x["cifras_comunes"]
                or len(
                    palabras(texto)
                    & palabras(x["titulo"] + " " + x.get("resumen", ""))
                )
                >= 3
            ):
                ev.append(
                    dict(
                        tipo="verificacion_publicada",
                        fuente=x["medio"] + " (fuente SECUNDARIA)",
                        url=x["enlace"],
                        sha256=x["sha256_archivo"],
                        texto=(x["titulo"] + ". " + x.get("resumen", ""))[:500],
                        similitud=x["similitud"],
                        categorias=x.get("categorias"),
                    )
                )
    out["evidencia"].extend(ev)
    # capa 5: solo con evidencia
    if ev and usar_modelo:
        try:
            j = capa5(texto, ev)
            out["capas"]["5"] = j
            rel = j.get("relacion")
            e = ev[(int(j.get("evidencia") or 1) - 1) % len(ev)]
            if rel in ("apoya", "contradice"):
                sec = e["tipo"] == "verificacion_publicada"
                out.update(
                    veredicto="coincide" if rel == "apoya" else "no_coincide",
                    autor="modelo:qwen3-8b-v1",
                    capa=5,
                    confianza="baja",
                    metodo="modelo local abierto juzga la evidencia recuperada"
                    + (" (fuente secundaria)" if sec else ""),
                    nota=j.get("motivo"),
                )
        except Exception as ex:
            out["capas"]["5"] = {"error": str(ex)}
    if out["veredicto"] == "pendiente":
        out["metodo"] = (
            (
                "evidencia recuperada sin veredicto ("
                + ", ".join(sorted({e["tipo"] for e in ev}))
                + ")"
            )
            if ev
            else "ninguna capa tiene datos para esta afirmación"
        )
    out["segundos"] = round(time.time() - t0, 1)
    return out


# ------------------------------------------------------------------------- HTTP
PAGINA = """<!doctype html><meta charset=utf-8><title>Verificador \
local</title><style>body{font:15px system-ui;max-width:900px;margin:2em auto}
textarea{width:100%;height:5em}pre{background:#f4f4f4;padding:1em;white-space:pre-wrap}</style>
<h1>Verificador local (candidato, sin verificar)</h1>
<textarea id=t placeholder="Afirmación"></textarea><br><input id=f \
placeholder="fecha AAAA-MM-DD"> <label><input type=checkbox id=m> modelo (capa \
5)</label>
<button onclick="go()">Verificar</button><pre id=o></pre>
<script>async function go(){o.textContent='...';const r=await \
fetch('/verificar',{method:'POST',headers:{'Content-Type':'application/json'},body:JSON.stringify({texto:t.value,fecha:f.value||undefined,modelo:m.checked})});o.textContent=JSON.stringify(await r.json(),null,1)}</script>"""


HOSTS_OK = {f"127.0.0.1:{PUERTO}", f"localhost:{PUERTO}"}
MAX_CUERPO = 64 * 1024


class H(BaseHTTPRequestHandler):
    def _host_ok(self):
        """Solo con Host propio (contra el «DNS rebinding», 2026-11-30)."""
        if self.headers.get("Host", "") in HOSTS_OK:
            return True
        self._json({"error": "Host no admitido"}, 403)
        return False

    def _json(self, o, c=200):
        b = json.dumps(o, ensure_ascii=False).encode()
        self.send_response(c)
        self.send_header("Content-Type", "application/json; charset=utf-8")
        self.send_header("Content-Length", str(len(b)))
        self.end_headers()
        self.wfile.write(b)

    def do_GET(self):
        if not self._host_ok():
            return
        u = urlparse(self.path)
        if u.path == "/salud":
            return self._json(
                dict(
                    ok=True,
                    version=VERSION,
                    puerto=PUERTO,
                    verificaciones_indexadas=len(VER.items),
                    memoria=len(MEM.items),
                    pasajes=len(PAS.P),
                )
            )
        if u.path == "/verificar":
            # solo por POST en JSON (2026-11-30): un GET lo dispara cualquier
            # web con un <img>
            return self._json({"error": "usa POST con JSON"}, 405)
        b = PAGINA.encode()
        self.send_response(200)
        self.send_header("Content-Type", "text/html; charset=utf-8")
        self.end_headers()
        self.wfile.write(b)

    def do_POST(self):
        if not self._host_ok():
            return
        if urlparse(self.path).path != "/verificar":
            return self._json({"error": "ruta no encontrada"}, 404)
        tipo = self.headers.get("Content-Type", "").split(";")[0].strip()
        if tipo != "application/json":
            return self._json({"error": "Content-Type: application/json"}, 415)
        try:
            n = int(self.headers.get("Content-Length") or 0)
        except ValueError:
            n = -1
        if n < 0 or n > MAX_CUERPO:
            return self._json({"error": "cuerpo vacío o demasiado grande"}, 413)
        try:
            q = json.loads(self.rfile.read(n) or b"{}")
        except Exception:
            return self._json({"error": "JSON no válido"}, 400)
        try:
            self._json(verificar(q))
        except Exception as e:
            self._json({"error": str(e)}, 500)

    def log_message(self, *a):
        pass


if __name__ == "__main__":
    if len(sys.argv) > 1 and sys.argv[1] == "--una":  # prueba sin servidor
        print(
            json.dumps(
                verificar(
                    {
                        "texto": sys.argv[2],
                        "fecha": sys.argv[3] if len(sys.argv) > 3 else None,
                    }
                ),
                ensure_ascii=False,
                indent=1,
            )
        )
        sys.exit()
    open(os.path.join(DIR, "servicio.pid"), "w").write(str(os.getpid()))
    threading.Thread(target=bucle_indice, daemon=True).start()
    print(f"Verificador en http://127.0.0.1:{PUERTO}", flush=True)
    ThreadingHTTPServer(("127.0.0.1", PUERTO), H).serve_forever()
