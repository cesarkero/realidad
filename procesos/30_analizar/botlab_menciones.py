#!/usr/bin/env python3
"""SOCIAL-LAB · menciones: busca en la base los mensajes que citan a una
persona, entidad o tema.

Capas (cada mención lleva la de su método):
  a  nombre     nombre completo y variantes, alias de Wikidata (extracto
                local), alias curados (modelo/botlab/alias.csv), @cuentas
                oficiales y #etiquetas que repiten el nombre. Homónimos: por
                contexto o marcados «¿homónimo?»
  b  alusión    b1 mote (modelo/botlab/apodos.csv) · b2 cargo resuelto por
                fecha (modelo/botlab/cargos.csv)
  c  semántica  temas (modelo/botlab/temas.csv) y paráfrasis por embeddings
                multilingual-e5 (umbral calibrado a mano)

Corpus: comentarios de YouTube (yt_comentario, sin los vídeos fuera de ámbito ni
los borrados), publicaciones de X y publicaciones de las cuentas de medios en
Bluesky (sin republicaciones). Solo lee la base (RO); no llama a ninguna API.

Etapas:  python3 -I procesos/30_analizar/botlab_menciones.py detectar | embeber
         | semantica | exportar
Salida derivada: data/botlab/menciones/ ; web: web/datos/botlab/menciones/"""

import csv, gzip, json, os, re, sqlite3, sys, unicodedata, collections, datetime
import hashlib
import numpy as np

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
# claves y datos privados, fuera del repositorio y de Insync (2026-11-21)
PRIV = os.environ.get(
    "REALIDAD_PRIVADO", os.path.expanduser("~/.realidad-privado")
)
DB = os.path.join(RAIZ, "data/realidad.sqlite")
MOD = os.path.join(RAIZ, "modelo/botlab")
WD = os.path.join(RAIZ, "fuentes/WIKIDATA/extracto")
OUT = os.path.join(RAIZ, "data/botlab/menciones")
# Directorio de datos de SOCIAL-LAB: por defecto el público (web/datos/botlab);
# para la beta, BOTLAB_DATOS=web/datos_beta/botlab y «completo»
DATOS = os.path.join(RAIZ, os.environ.get("BOTLAB_DATOS", "web/datos/botlab"))
WEB = os.path.join(DATOS, "menciones")
CLAS = os.path.join(RAIZ, "fuentes/BOTLAB/clasificacion")


def plano(s):
    return "".join(
        c
        for c in unicodedata.normalize("NFD", s)
        if not unicodedata.combining(c)
    )


def norm(s):
    return " ".join(re.findall(r"[a-z0-9]+", plano(s.lower())))


def leer_csv(nombre):
    with open(os.path.join(MOD, nombre), encoding="utf8") as f:
        return list(csv.DictReader(f))


# Entes de las citas con alias de mayúscula exacta: medios y programas,
# candidaturas del 29-N y pódcast (mismas columnas)
ENTES_CITAS = (
    "medios_citas.csv",
    "candidaturas_citas.csv",
    "podcasts_citas.csv",
)


def leer_entes_citas():
    return [r for f in ENTES_CITAS for r in leer_csv(f)]


def exacto_de(texto):
    """Forma que debe tener el texto original (con sus mayúsculas) para
    contar: las palabras, sin tildes ni signos."""
    return " ".join(re.findall(r"[A-Za-z0-9]+", plano(texto)))


def con_db():
    return sqlite3.connect("file:%s?mode=ro" % DB, uri=True)


# Seudónimos (2026-11-15, decisión del usuario): los particulares salen con su
# seudónimo; con nombre, las cuentas de relevancia pública y la propia del
# usuario. Tabla local que escribe procesos/40_publicar/botlab_seudonimos.R (no
# se publica).
SEUD = os.path.join(RAIZ, "data/botlab/seudonimos.tsv")
NIVEL_COMPLETO = len(sys.argv) > 2 and sys.argv[2] == "completo"


def cargar_seudonimos():
    if not os.path.exists(SEUD):
        sys.exit(
            "Falta data/botlab/seudonimos.tsv: ejecuta antes  Rscript "
            "procesos/40_publicar/botlab_seudonimos.R"
        )
    por_id, por_usuario, publicos = {}, {}, set()
    with open(SEUD, encoding="utf8", newline="") as f:
        for r in csv.DictReader(f, delimiter="\t"):
            # nivel «completo» (python botlab_menciones.py exportar completo; NO
            # probado): todos con nombre
            v = (
                r["seudonimo"],
                r["publica"] == "1" or NIVEL_COMPLETO,
                r["excluida"] == "1",
            )
            por_id[(r["red"], r["id_red"])] = v
            if r["usuario"]:
                por_usuario[(r["red"], r["usuario"].lower().lstrip("@"))] = v
                if v[1]:
                    publicos.add(r["usuario"].lower().lstrip("@"))
    return por_id, por_usuario, publicos


_PUBLICOS = set()


def ocultar_menciones(t):
    """@usuario de terceros fuera del texto, salvo cuentas de relevancia
    pública."""
    return re.sub(
        r"@([\w.\-]+)",
        lambda m: (
            m.group(0) if m.group(1).lower() in _PUBLICOS else "@[usuario]"
        ),
        t,
    )


# ----------------------------------------------------------- entidades y claves
class Entes:
    def __init__(self, c):
        self.ent = {}  # id -> dict(nombre, tipo, qid, desc, origen)
        # tupla de tokens -> lista de dict(ent, via, exacto, solo_apellido)
        self.claves = {}
        self.handles = {}  # @usuario normalizado -> ent
        # clave normalizada -> n personas de Wikidata con esa etiqueta (otras)
        self.pend_hom = {}
        self._cargar(c)

    def _alta(
        self, ent, via, texto, exacto=None, solo_apellido=False, minlen=7
    ):
        k = tuple(norm(texto).split())
        if not k:
            return
        if len(k) == 1 and via in ("nombre", "alias_wd", "variante"):
            return
        if (
            via in ("nombre", "alias_wd", "variante")
            and len(" ".join(k)) < minlen
        ):
            return
        lst = self.claves.setdefault(k, [])
        for x in lst:
            if x["ent"] == ent and x["via"] == via:
                return
        lst.append(
            dict(ent=ent, via=via, exacto=exacto, solo_apellido=solo_apellido)
        )

    def _cargar(self, c):
        ents = {}
        for i, n, t, q, d in c.execute(
            "SELECT id, nombre, tipo, wikidata_qid, descripcion FROM ente "
            "WHERE es_ejemplo = 0"
        ):
            ents[i] = dict(nombre=n, tipo=t, qid=q, desc=d, origen="ente")
        qid2id = {v["qid"]: k for k, v in ents.items() if v["qid"]}
        nombre2id = collections.defaultdict(list)
        for k, v in ents.items():
            nombre2id[v["nombre"]].append(k)
        # entes extra (modelo/botlab/entes_extra.csv): se unen al ente si tienen
        # su qid medios, programas, candidaturas y pódcast de las citas
        # (ENTES_CITAS): un ente que ya está en la base no se duplica
        medios = [
            dict(r, descripcion="")
            for r in leer_entes_citas()
            if r["nombre"] not in nombre2id
        ]
        for r in leer_csv("entes_extra.csv") + medios:
            q = r["qid"] or None
            if q in qid2id:
                i = qid2id[q]
                if not ents[i].get("desc"):
                    ents[i]["desc"] = r["descripcion"]
                nombre2id[r["nombre"]].append(i)
            else:
                i = "x_" + hashlib.sha1((r["nombre"]).encode()).hexdigest()[:10]
                ents[i] = dict(
                    nombre=r["nombre"],
                    tipo=r["tipo"],
                    qid=q,
                    desc=r["descripcion"],
                    origen="extra",
                )
                nombre2id[r["nombre"]].append(i)
        # un pódcast que ya era ente de la base (p. ej. como medio) pasa a su
        # tipo propio
        for r in leer_entes_citas():
            if r["tipo"] == "podcast":
                for i in nombre2id.get(r["nombre"], []):
                    ents[i]["tipo"] = "podcast"
        self.ents_todos = ents
        self.nombre2id = nombre2id
        # nombres en Wikidata: etiquetas y alias de las personas de la base
        qids = {v["qid"] for v in ents.values() if v["qid"]}
        wd = {}
        with gzip.open(
            os.path.join(WD, "personas_nombres.tsv.gz"), "rt", encoding="utf8"
        ) as f:
            next(f)
            for l in f:
                p = l.rstrip("\n").split("\t")
                if len(p) >= 6 and p[0] in qids:
                    wd[p[0]] = p
        sitelinks = {}
        with gzip.open(
            os.path.join(WD, "humanos.tsv.gz"), "rt", encoding="utf8"
        ) as f:
            next(f)
            for l in f:
                p = l.split("\t")
                if p[0] in qids:
                    sitelinks[p[0]] = int(p[1])
        self.prominencia = {
            i: sitelinks.get(v["qid"], 0) for i, v in ents.items()
        }
        # nombres de pila y apellidos frecuentes entre las personas de la base
        # (para «Marta Sánchez» frente a «Fuera Sánchez»)
        pila_c, ape_c = collections.Counter(), collections.Counter()
        for v in ents.values():
            if v["tipo"] == "persona":
                tk = norm(v["nombre"]).split()
                if len(tk) >= 3:
                    pila_c[tk[0]] += 1
                    for w in tk[1:]:
                        if w not in PARTICULAS_N:
                            ape_c[w] += 1
        self.pilas = {w for w, n in pila_c.items() if n >= 2}
        self.apes = {w for w, n in ape_c.items() if n >= 3}
        # claves
        activos = set()
        for i, v in ents.items():
            if v["tipo"] != "persona":
                continue
            self._alta(i, "nombre", v["nombre"])
            activos.add(i)
        for i, a in c.execute("SELECT ente_id, alias FROM ente_alias"):
            if i in ents and ents[i]["tipo"] == "persona" and "," not in a:
                self._alta(i, "nombre", a)
        for i, v in ents.items():
            p = wd.get(v["qid"])
            if p:
                for etq in (p[1], p[2]):
                    if etq:
                        self._alta(i, "nombre", etq)
                for a in p[4].split("|"):
                    # un alias de Wikidata genérico («político español») no es
                    # un nombre: todas sus palabras llevarían mayúscula
                    if (
                        a
                        and all(
                            w[:1].isupper() or w in PARTICULAS
                            for w in a.split()
                        )
                        and a[:1].isupper()
                    ):
                        self._alta(i, "alias_wd", a)
        # variantes de los diputados y senadores: «Nombre Apellido1» (solo si el
        # apellido no es frecuente) y «Apellido1 Apellido2»
        ident = c.execute(
            "SELECT ente_id, valor FROM ente_identificador WHERE sistema IN "
            "('congreso_diputado','senado_senador') AND valor LIKE '%,"
            "%'"
        ).fetchall()
        frec = collections.Counter(re.split(r"[ ,]", v)[0] for _, v in ident)
        pila = collections.Counter(
            re.sub(r"\s.*", "", v.split(",", 1)[1].strip()) for _, v in ident
        )
        for i, v in ident:
            if i not in ents:
                continue
            ape, nom = [x.strip() for x in v.split(",", 1)]
            nom = re.sub(r"(?i)\s(de|del|de la|de las|de los)$", "", nom)
            ap = ape.split()
            if len(ap) == 2 and len(nom.split()) >= 1:
                if frec[ap[0]] < 5:
                    self._alta(i, "variante", "%s %s" % (nom, ap[0]))
                if pila[nom.split()[0]] < 3:
                    self._alta(i, "variante", ape)
        # alias curados: modelo/medios/alias.csv (los usa la cola de medios) y
        # modelo/botlab/alias.csv
        for archivo, base in (
            ("../medios/alias.csv", "ente"),
            ("alias.csv", "ente"),
        ):
            for r in leer_csv(archivo):
                nombre = r["ente"]
                ids = nombre2id.get(nombre, [])
                if not ids:
                    continue
                i = max(
                    ids,
                    key=lambda x: (
                        self.prominencia.get(x, 0),
                        x in qid2id.values(),
                    ),
                )
                sens = r.get("sensible", "no") == "si"
                al = r["alias"]
                un = len(norm(al).split()) == 1
                solo_ap = un and ents[i]["tipo"] == "persona"
                self._alta(
                    i,
                    "alias",
                    al,
                    exacto=plano(al) if sens else None,
                    solo_apellido=solo_ap,
                )
                # sin tildes ya cubierto por la normalización;
                # para exactos, también la forma sin tilde
                if plano(al) != al:
                    pass
                ents[i].setdefault("alias", []).append(al)
        # medios, programas, candidaturas y pódcast: todos los nombres con
        # mayúscula exacta («Horizonte» no es una palabra suelta)
        for r in leer_entes_citas():
            if r["tipo"] == "persona":
                continue
            i = max(
                nombre2id[r["nombre"]],
                key=lambda x: (
                    self.prominencia.get(x, 0),
                    x in qid2id.values(),
                ),
            )
            for al in [r["nombre"], *filter(None, r["alias"].split("|"))]:
                self._alta(i, "alias", al, exacto=exacto_de(al))
                ents[i].setdefault("alias", []).append(al)
        # motes
        self.apodos = leer_csv("apodos.csv")
        for r in self.apodos:
            ids = nombre2id.get(r["referente"], [])
            if not ids:
                print("apodo sin referente:", r["apodo"], r["referente"])
                continue
            i = max(ids, key=lambda x: self.prominencia.get(x, 0))
            self._alta(
                i,
                "apodo",
                r["apodo"],
                exacto=plano(r["apodo"]) if r["sensible"] == "si" else None,
            )
        # cuentas oficiales (canal.ente_id) y de Wikidata (P2002 = X, P12361 =
        # Bluesky)
        for i, plat, url in c.execute(
            "SELECT ente_id, plataforma, url FROM canal WHERE plataforma IN "
            "('x','bluesky') AND ente_id IS NOT NULL AND estado <> "
            "'baja'"
        ):
            if i in ents and ents[i]["tipo"] != "medio":
                m = re.search(
                    r"(?:x|twitter)\.com/([A-Za-z0-9_]+)|"
                    r"profile/([A-Za-z0-9_.-]+)",
                    url,
                )
                if m:
                    self.handles[
                        norm(
                            (m.group(1) or m.group(2)).split(".")[0]
                            if plat == "bluesky"
                            else (m.group(1))
                        ).replace(" ", "")
                    ] = i
        for q, p, t, url in c.execute(
            "SELECT qid, propiedad, tipo, url FROM wd_enlace WHERE tipo IN "
            "('x','bluesky')"
        ):
            if q in qid2id and ents[qid2id[q]]["tipo"] != "medio":
                h = url.rstrip("/").split("/")[-1]
                self.handles.setdefault(norm(h).replace(" ", ""), qid2id[q])
        self.handles = {h: i for h, i in self.handles.items() if len(h) >= 5}
        # extras con cuenta: todos los de entes_extra ya tienen alias propios;
        # las cuentas se añaden en alias.csv si hace falta claves concatenadas
        # para #etiquetas: #PedroSanchez
        self.concat = {}
        for k, lst in self.claves.items():
            if len(k) >= 2 or any(x["via"] in ("alias", "apodo") for x in lst):
                if len("".join(k)) >= 5:
                    self.concat.setdefault("".join(k), []).extend(lst)
        # homónimos dentro de la base: la misma clave para varias entidades
        self.ambiguas = {
            k: sorted({x["ent"] for x in v})
            for k, v in self.claves.items()
            if len({x["ent"] for x in v}) > 1
        }
        # homónimos del mundo (Wikidata): otras personas con la misma
        # etiqueta/alias que alguna clave de varias palabras
        claves2 = {k for k in self.claves if len(k) >= 2}
        yo = collections.defaultdict(set)
        for k, lst in self.claves.items():
            for x in lst:
                if ents[x["ent"]]["qid"]:
                    yo[k].add(ents[x["ent"]]["qid"])
        n = collections.Counter()
        with gzip.open(
            os.path.join(WD, "personas_nombres.tsv.gz"), "rt", encoding="utf8"
        ) as f:
            next(f)
            for l in f:
                p = l.rstrip("\n").split("\t")
                if len(p) < 6:
                    continue
                for etq in {p[1], p[2], *p[4].split("|")}:
                    if etq:
                        k = tuple(norm(etq).split())
                        if k in claves2 and p[0] not in yo.get(k, ()):
                            n[k] += 1
        self.hom_wd = n


PARTICULAS = {
    "de",
    "del",
    "la",
    "las",
    "los",
    "y",
    "i",
    "van",
    "von",
    "da",
    "do",
    "dos",
    "el",
    "bin",
    "al",
}
PARTICULAS_N = {
    "de",
    "del",
    "la",
    "las",
    "los",
    "y",
    "i",
    "van",
    "von",
    "da",
    "do",
    "dos",
    "el",
    "bin",
    "al",
}
TITULOS = {
    "sr",
    "sra",
    "don",
    "dona",
    "presidente",
    "presidenta",
    "ministro",
    "ministra",
    "senor",
    "senora",
    "el",
    "la",
    "de",
    "del",
    "que",
    "a",
    "con",
    "y",
    "no",
    "si",
    "es",
    "por",
    "lo",
    "al",
    "este",
    "ese",
    "ese",
    "mi",
    "su",
    "tu",
    "contra",
    "para",
    "como",
}


PRESI_SI = {
    "que",
    "ha",
    "ya",
    "no",
    "es",
    "se",
    "ni",
    "lo",
    "le",
    "debe",
    "deberia",
    "tiene",
    "dice",
    "dijo",
    "esta",
    "estaba",
    "va",
    "fue",
    "sera",
    "solo",
    "tambien",
    "puede",
    "pudo",
    "quiere",
    "sabe",
    "miente",
    "mintio",
    "hizo",
    "hace",
    "sigue",
    "sale",
    "vive",
    "cree",
    "habla",
    "hablo",
    "anuncia",
    "anuncio",
    "afirma",
    "asegura",
    "pide",
    "pidio",
    "defiende",
    "responde",
    "comparece",
    "convoca",
    "dimita",
    "dimitir",
    "dimision",
    "ha",
    "han",
    "había",
    "habia",
    "era",
    "son",
    "nos",
    "os",
    "me",
    "te",
}
REY_NO = {
    "emerito",
    "de",
    "del",
    "carlos",
    "charles",
    "mohamed",
    "abdala",
    "salman",
    "leon",
    "midas",
    "sol",
    "juan",
    "leopoldo",
    "alberto",
    "harald",
    "guillermo",
    "federico",
    "willem",
    "felipe",
}
REY_OTROS = {
    "reino unido",
    "inglaterra",
    "britanico",
    "britanica",
    "marruecos",
    "belgica",
    "holanda",
    "paises bajos",
    "suecia",
    "noruega",
    "dinamarca",
    "arabia",
    "jordania",
    "tailandia",
    "japon",
    "carlos iii",
    "harry",
    "meghan",
}


class Detector:
    def __init__(self, E, ctx_pol):
        self.E = E
        self.maxn = max(len(k) for k in E.claves)
        self.ctx = ctx_pol
        self.cargos = []
        ids = {}
        for r in leer_csv("cargos.csv"):
            ents = E.nombre2id.get(r["persona"])
            if not ents:
                print("cargo sin persona:", r["persona"])
                continue
            i = max(ents, key=lambda x: E.prominencia.get(x, 0))
            pats = [p for p in r["patron"].split("|")]
            # el cargo no vale si sigue «de <otro sitio>» (presidente del
            # Gobierno de Aragón) o un gentilicio de otra autonomía
            self.cargos.append(
                dict(
                    re=re.compile(
                        r"(?<![a-z0-9])(?:%s)(?![a-z0-9])(?! (?:de|del) "
                        r"(?!espana\b)[a-z])(?! (?:vasco|valenciano|"
                        r"valenciana|canario|balear|navarro|andaluz|"
                        r"gallego|catalan|aragones|extremeno|murciano|"
                        r"cantabro|riojano|asturiano|autonomico|"
                        r"regional)\b)" % "|".join(re.escape(p) for p in pats)
                    ),
                    cargo=r["cargo"],
                    ent=i,
                    desde=r["desde"],
                    hasta=r["hasta"] or "9999",
                    implicito=r["implicito"] == "si",
                )
            )
        self.partidos_ctx = {}

    def tokens(self, texto):
        t = re.sub(r"https?://\S+", " ", texto)
        # @usuario: solo vale si es una cuenta conocida; el resto son nombres de
        # otros comentaristas
        arrobas = [
            m.group(1) for m in re.finditer(r"@([A-Za-z0-9_.\-]{2,})", t)
        ]
        t = re.sub(r"@[A-Za-z0-9_.\-]+", " ", t)
        etiquetas = [m.group(1) for m in re.finditer(r"#(\w+)", t)]
        t = re.sub(r"#\w+", " ", t)
        ts = [
            (m.group(0), m.start(), m.end())
            for m in re.finditer(r"[A-Za-z0-9]+", plano(t))
        ]
        return ts, plano(t), arrobas, etiquetas

    def detectar_ab(self, texto, fecha, titulo_video=""):
        """Devuelve lista de (ent, capa, via, clave, flag) sin duplicar
        entidad por (capa,via)."""
        E = self.E
        out = []
        ts, tp, arrobas, etiquetas = self.tokens(texto)
        low = [t[0].lower() for t in ts]
        i = 0
        while i < len(ts):
            hit = None
            for n in range(min(self.maxn, len(ts) - i), 0, -1):
                k = tuple(low[i : i + n])
                lst = E.claves.get(k)
                if not lst:
                    continue
                for x in lst:
                    if x["exacto"] is not None:
                        raw = " ".join(t[0] for t in ts[i : i + n])
                        if raw != x["exacto"]:
                            continue
                    if x["solo_apellido"] and n == 1:
                        # «Marta Sánchez»: va tras un nombre de pila o ante otro
                        # apellido, no es él; «Fuera Sánchez» sí
                        if (
                            i > 0
                            and low[i - 1] in E.pilas
                            and re.fullmatch(
                                r"\s*", tp[ts[i - 1][2] : ts[i][1]]
                            )
                        ):
                            continue
                        if (
                            i + 1 < len(ts)
                            and low[i + 1] in E.apes
                            and ts[i + 1][0][0].isupper()
                            and re.fullmatch(
                                r"\s*", tp[ts[i][2] : ts[i + 1][1]]
                            )
                        ):
                            continue
                    hit = (n, k, lst)
                    break
                if hit:
                    break
            if not hit:
                i += 1
                continue
            n, k, lst = hit
            cand = [x for x in lst if x["exacto"] is None or True]
            ents = sorted({x["ent"] for x in cand})
            for e in ents:
                xs = [x for x in cand if x["ent"] == e]
                prio = {
                    "apodo": 0,
                    "alias": 1,
                    "nombre": 2,
                    "variante": 3,
                    "alias_wd": 4,
                }
                x = min(xs, key=lambda x: prio[x["via"]])
                flag = ""
                if len(ents) > 1:
                    # homónimo dentro de la base: gana quien tiene un partido
                    # nombrado en el contexto; si no, el más conocido (marcado)
                    flag = "homonimo"
                out.append(
                    [
                        e,
                        "b" if x["via"] == "apodo" else "a",
                        x["via"],
                        " ".join(k),
                        flag,
                        (i, n),
                    ]
                )
            i += n
        # reduce ambigüedad: si varias entidades por la misma clave, solo la más
        # prominente (marcada)
        res = {}
        porpos = collections.defaultdict(list)
        for r in out:
            porpos[r[5]].append(r)
        for pos, rs in porpos.items():
            if len(rs) > 1:
                rs = [max(rs, key=lambda r: E.prominencia.get(r[0], 0))]
                rs[0][4] = "homonimo"
            for r in rs:
                res.setdefault((r[0], r[1]), r)
        # ¿homónimo del mundo?: clave de varias palabras con otras personas en
        # Wikidata y sin contexto político
        tn = " " + norm(texto + " " + titulo_video) + " "
        ctxp = None
        for key, r in list(res.items()):
            if r[4]:
                continue
            k = tuple(r[3].split())
            if r[1] == "a" and len(k) >= 2 and E.hom_wd.get(k):
                if ctxp is None:
                    ctxp = any((" %s " % w) in tn for w in self.ctx)
                if not ctxp:
                    r[4] = "homonimo"
        # cuentas y etiquetas
        for h in arrobas:
            e = E.handles.get(norm(h).replace(" ", ""))
            if e and (e, "a") not in res:
                res[(e, "a")] = [e, "a", "cuenta", "@" + h, "", None]
        for h in etiquetas:
            hn = norm(h).replace(" ", "")
            for x in E.concat.get(hn, []):
                if (x["ent"], "a") not in res and x["ent"] not in {
                    k[0] for k in res
                }:
                    res[(x["ent"], "a")] = [
                        x["ent"],
                        "a",
                        "etiqueta",
                        "#" + h,
                        "",
                        None,
                    ]
                    break
        # b2 cargos por fecha
        tn1 = norm(texto)
        d10 = (fecha or "")[:10]
        if d10:
            otros = {k[0] for k in res}
            for cg in self.cargos:
                if not (cg["desde"] <= d10 < cg["hasta"]):
                    continue
                m = cg["re"].search(tn1)
                if not m:
                    continue
                if cg["implicito"]:
                    # «el presidente» / «el rey» sin más: solo si no sigue un
                    # nombre, un gentilicio o «de»; y no si el mensaje ya nombra
                    # a otra persona
                    pl = plano(texto)
                    mm = re.search(
                        r"(?<![A-Za-z0-9])"
                        + r"\s+".join(map(re.escape, m.group(0).split()))
                        + r"(\W*)(\w*)",
                        pl,
                        flags=re.I,
                    )
                    if not mm:
                        continue
                    sep, nxt = mm.group(1), mm.group(2).lower()
                    fin = bool(re.search(r"[,.;:!?)\"”…]|\n", sep)) or (
                        sep == "" and nxt == ""
                    )
                    if cg["cargo"].startswith("rey"):
                        if not fin and (
                            nxt in REY_NO or mm.group(2)[:1].isupper()
                        ):
                            continue
                        if any(
                            (" %s " % w) in (" " + tn1 + " ") for w in REY_OTROS
                        ):
                            continue
                    elif not (fin or nxt in PRESI_SI):
                        continue
                    if any(
                        self.E.ents_todos[o]["tipo"] == "persona"
                        and o != cg["ent"]
                        for o in otros
                    ):
                        continue
                if (
                    (cg["ent"], "b") in res
                    or (cg["ent"], "a") in res
                    and not cg["implicito"]
                    and False
                ):
                    continue
                if (cg["ent"], "b") not in res:
                    res[(cg["ent"], "b")] = [
                        cg["ent"],
                        "b",
                        "cargo",
                        cg["cargo"],
                        "implicito" if cg["implicito"] else "",
                        None,
                    ]
        return [r[:5] for r in res.values()]


# ----------------------------------------------------------------------- corpus
def cargar_corpus(c):
    fuera = {r["video_id"] for r in leer_csv("videos_fuera.csv")}
    titulos = dict(c.execute("SELECT id, COALESCE(titulo,'') FROM yt_video"))
    corp = []
    # cuentas retiradas a petición ($REALIDAD_PRIVADO/botlab/retiradas.csv): sus
    # mensajes no entran en nada de lo publicado
    f_ret = os.path.join(PRIV, "botlab", "retiradas.csv")
    filas_ret = (
        list(csv.DictReader(open(f_ret, encoding="utf8")))
        if os.path.exists(f_ret)
        else []
    )
    ret = {
        (r["red"].strip().lower(), r["cuenta_id"].strip().lower().lstrip("@"))
        for r in filas_ret
    }
    for idr, usu in c.execute(
        "SELECT id_red, usuario FROM perfil_red WHERE red='x' AND usuario "
        "IS NOT NULL"
    ):
        if ("x", idr.lower()) in ret:
            ret.add(("x", usu.lower()))
    por_id, por_usuario, publicos = cargar_seudonimos()
    _PUBLICOS.update(publicos)
    sin = (None, False, False)
    for id_, vid, aut, nom, txt, fe, mg in c.execute(
        "SELECT id, video_id, autor_yt, autor_nombre, texto, publicado_en, "
        "me_gusta FROM yt_comentario "
        "WHERE texto IS NOT NULL AND desaparecido_en IS NULL AND autor_yt "
        "IS NOT NULL"
    ):
        sd, pb, ex = por_id.get(("youtube", aut), sin)
        if (
            vid in fuera
            or ("youtube", (aut or "").lower()) in ret
            or ex
            or sd is None
        ):
            continue
        corp.append(
            dict(
                id=id_,
                f="yt",
                autor=aut,
                nombre=nom if pb else sd,
                texto=txt,
                fecha=fe,
                video=vid,
                titulo=titulos.get(vid, ""),
                url=("https://www.youtube.com/watch?v=%s&lc=%s" % (vid, id_))
                if pb
                else None,
                likes=mg or 0,
                pub=pb,
            )
        )
    for id_, au, nom, txt, fe, url, canal in c.execute(
        "SELECT id, autor_red, autor_nombre, texto, publicado_en, url, "
        "canal_id FROM publicacion WHERE red='x' AND texto IS NOT NULL"
    ):
        sd, pb, ex = por_usuario.get(("x", (au or "").lower()), sin)
        if ("x", (au or "").lower()) in ret or ex or sd is None:
            continue
        corp.append(
            dict(
                id=id_,
                f="x",
                autor=au,
                nombre=("@" + au) if pb else sd,
                texto=txt,
                fecha=fe,
                video=None,
                titulo="",
                url=url if pb else None,
                likes=0,
                pub=pb,
            )
        )
    for id_, nom, txt, fe, url, canal in c.execute(
        "SELECT p.id, c.nombre, p.texto, p.publicado_en, p.url, p.canal_id "
        "FROM publicacion p JOIN canal c ON c.id = p.canal_id "
        "WHERE p.red='bluesky' AND p.tipo <> 'republicacion' AND p.texto IS "
        "NOT NULL"
    ):
        corp.append(
            dict(
                id=id_,
                f="bs",
                autor=canal,
                nombre=nom,
                texto=txt,
                fecha=fe,
                video=None,
                titulo="",
                url=url,
                likes=0,
                pub=True,
            )
        )
    return corp


def etapa_detectar():
    os.makedirs(OUT, exist_ok=True)
    c = con_db()
    E = Entes(c)
    print(
        "entidades:",
        len(E.ents_todos),
        "claves:",
        len(E.claves),
        "cuentas:",
        len(E.handles),
        "ambiguas:",
        len(E.ambiguas),
    )
    ctx = [
        l.strip()
        for l in open(
            os.path.join(MOD, "contexto_politico.txt"), encoding="utf8"
        )
        if l.strip() and not l.startswith("#")
    ]
    D = Detector(E, ctx)
    corp = cargar_corpus(c)
    if os.environ.get("LIMITE"):
        import random

        random.seed(1)
        corp = random.sample(corp, int(os.environ["LIMITE"]))
    print("mensajes:", collections.Counter(m["f"] for m in corp))
    filas = []
    for j, m in enumerate(corp):
        for ent, capa, via, clave, flag in D.detectar_ab(
            m["texto"], m["fecha"], m["titulo"]
        ):
            filas.append((j, ent, capa, via, clave, flag))
        if j % 200000 == 0:
            print(j, len(filas), flush=True)
    import pandas as pd

    df = pd.DataFrame(
        filas, columns=["j", "ent", "capa", "via", "clave", "flag"]
    )
    df["msg"] = [corp[j]["id"] for j in df["j"]]
    df["f"] = [corp[j]["f"] for j in df["j"]]
    df.drop(columns=["j"]).to_parquet(
        os.path.join(
            OUT,
            "menciones_ab%s.parquet"
            % ("_muestra" if os.environ.get("LIMITE") else ""),
        )
    )
    print(df.groupby(["capa", "via"]).size())
    print(df["f"].value_counts())


def etapa_embeber():
    """Embeddings e5 (multilingual-e5-base, fp16, GPU) de los comentarios de
    YouTube y las publicaciones de X."""
    import torch
    from transformers import AutoTokenizer, AutoModel

    c = con_db()
    corp = [m for m in cargar_corpus(c) if m["f"] in ("yt", "x")]
    ids = [m["id"] for m in corp]
    textos = [
        re.sub(r"https?://\S+", " ", m["texto"])
        .replace("\u200b", "")
        .strip()[:400]
        or "."
        for m in corp
    ]
    dev = "cuda" if torch.cuda.is_available() else "cpu"
    M = "intfloat/multilingual-e5-base"
    tk = AutoTokenizer.from_pretrained(M, local_files_only=True)
    mod = AutoModel.from_pretrained(M, local_files_only=True).eval()
    if dev == "cuda":
        mod = mod.half().to(dev)
    orden = np.argsort([len(t) for t in textos])
    V = np.zeros((len(textos), 768), dtype=np.float16)
    B = 256
    for j in range(0, len(orden), B):
        idx = orden[j : j + B]
        b = tk(
            ["query: " + textos[i] for i in idx],
            padding=True,
            truncation=True,
            max_length=96,
            return_tensors="pt",
        ).to(dev)
        with torch.no_grad():
            o = mod(**b).last_hidden_state
        k = b["attention_mask"].unsqueeze(-1)
        v = torch.nn.functional.normalize((o * k).sum(1) / k.sum(1), dim=1)
        V[idx] = v.float().cpu().numpy().astype(np.float16)
        if (j // B) % 100 == 0:
            print(j, len(orden), flush=True)
    os.makedirs(OUT, exist_ok=True)
    np.save(os.path.join(OUT, "emb_e5base.npy"), V)
    json.dump(ids, open(os.path.join(OUT, "emb_ids.json"), "w"))
    print("hecho", V.shape)


def etapa_semantica():
    """Capa c: temas (palabras clave = capa a, vía «palabra»; el resto por
    embeddings = capa c) y entidades por paráfrasis."""
    import pandas as pd
    from sklearn.linear_model import LogisticRegression

    tau = float(os.environ.get("TAU", "0.9"))
    c = con_db()
    corp = cargar_corpus(c)
    V = np.load(os.path.join(OUT, "emb_e5base.npy")).astype(np.float32)
    ids = json.load(open(os.path.join(OUT, "emb_ids.json")))
    fila = {m: i for i, m in enumerate(ids)}
    pos_yx = np.array([fila.get(m["id"], -1) for m in corp])
    tn = [" " + norm(m["texto"]) + " " for m in corp]
    esyx = pos_yx >= 0
    rng = np.random.default_rng(5)

    def entrenar(mask_corp):
        """mask_corp: bool sobre corp (positivos). Entrena sobre yt/x y
        devuelve p para cada fila de V."""
        pos = pos_yx[mask_corp & esyx]
        if len(pos) > 15000:
            pos = rng.choice(pos, 15000, replace=False)
        marc = np.zeros(len(ids), bool)
        marc[pos_yx[mask_corp & esyx]] = True
        neg = np.where(~marc)[0]
        neg = rng.choice(
            neg, min(len(neg), max(3 * len(pos), 20000)), replace=False
        )
        X = np.vstack([V[pos], V[neg]])
        y = np.r_[np.ones(len(pos)), np.zeros(len(neg))]
        lr = LogisticRegression(
            C=2.0, max_iter=300, class_weight="balanced"
        ).fit(X, y)
        return lr.predict_proba(V)[:, 1], marc

    filas = []
    # --- temas
    for t in leer_csv("temas.csv"):
        rx = re.compile(r"(?<![a-z0-9])(?:%s)(?![a-z0-9])" % t["palabras"])
        mask = np.array([bool(rx.search(x)) for x in tn])
        tid = "t_" + t["id"]
        for j in np.where(mask)[0]:
            filas.append((corp[j]["id"], tid, "a", "palabra", "", ""))
        if mask[esyx].sum() >= 50:
            p, marc = entrenar(mask)
            for i in np.where((~marc) & (p >= tau))[0]:
                filas.append(
                    (ids[i], tid, "c", "semantica", "p=%.2f" % p[i], "")
                )
        print(t["id"], int(mask.sum()), flush=True)
    # --- entidades con muchas menciones por nombre/mote (sin homónimos):
    # paráfrasis
    ab = pd.read_parquet(os.path.join(OUT, "menciones_ab.parquet"))
    ab = ab[(ab.f != "bs") & (ab.flag != "homonimo")]
    cnt = ab.groupby("ent").size()
    idc = {m["id"]: j for j, m in enumerate(corp)}
    for ent in cnt[cnt >= int(os.environ.get("MINPOS", "200"))].index:
        sub = ab[ab.ent == ent]
        mask = np.zeros(len(corp), bool)
        mask[[idc[m] for m in sub.msg]] = True
        p, marc = entrenar(mask)
        n = 0
        for i in np.where((~marc) & (p >= tau))[0]:
            filas.append((ids[i], ent, "c", "semantica", "p=%.2f" % p[i], ""))
            n += 1
        print(ent, int(mask.sum()), n, flush=True)
    df = pd.DataFrame(
        filas, columns=["msg", "ent", "capa", "via", "clave", "flag"]
    )
    df["f"] = df.msg.map({m["id"]: m["f"] for m in corp})
    df.to_parquet(os.path.join(OUT, "menciones_tc.parquet"))
    print(df.groupby(["capa", "via"]).size())


# ------------------------------------------------------------ exportar a la web
import regex as _rx

sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))
import botlab_datos as _datos

_DIR = _rx.compile(
    r"(?i)\b(calle|c/|avenida|avda\.?|av\.|plaza|pza\.?|paseo|ronda|"
    r"traves[íi]a|carrer|rúa|rua|kalea)\s+(de(l| la| los| "
    r"las)?\s+)?[\p{Lu}][\p{L}\p{M}' .-]{1,40}?,?\s*(n\.?\s*[ºo°]\s*|"
    r"número\s*)?(?!(1[89]|20)\d\d\b)\d{1,4}\b(?!\s*%)[^.;\n]{0,30}"
)
_MAIL = _rx.compile(r"[\w.+-]+@[\w-]+\.[\w.-]+")
_TEL = _rx.compile(
    r"(?<!\d)(?:\+34[\s.-]?)?[6-9]\d{2}[\s.-]?\d{3}[\s.-]?\d{3}(?!\d)"
)


def limpio(t):
    """Texto publicable: sin direcciones postales (misma regla que
    R/botlab.R: .sin_direcciones), correos ni teléfonos."""
    # 2026-11-14: reglas públicas de modelo/botlab/datos_personales*.csv
    # (regla:botlab-datos-personales-v1)
    t = _datos.retirar(t)
    t = _DIR.sub("[dato personal retirado]", t)
    t = _MAIL.sub("[dato personal retirado]", t)
    t = _TEL.sub("[dato personal retirado]", t)
    return t.replace("\u200b", "").strip()


def clave_texto(t):
    t = re.sub(r"https?://\S+|@\w+|^rt\s+|[0-9]+", " ", t.lower())
    return " ".join(re.sub(r"[^a-záéíóúüñ#]+", " ", t).split())


CARGO_VIGENTE = {}


def _cargar_cargo_vigente():
    for r in csv.DictReader(
        open(os.path.join(RAIZ, "modelo/botlab/cargos.csv"), encoding="utf8")
    ):
        if (
            not (r.get("hasta") or "").strip()
            and r.get("persona")
            and r.get("cargo")
        ):
            CARGO_VIGENTE[plano(r["persona"])] = r["cargo"]


def etapa_exportar():
    _cargar_cargo_vigente()
    import pandas as pd

    c = con_db()
    E = Entes(c)
    corp = cargar_corpus(c)
    por_id = {m["id"]: m for m in corp}
    ab = pd.read_parquet(os.path.join(OUT, "menciones_ab.parquet"))
    tc = pd.read_parquet(os.path.join(OUT, "menciones_tc.parquet"))
    df = pd.concat([ab, tc], ignore_index=True)
    # cuentas excluidas o retiradas después de detectar: sus mensajes ya no
    # están en el corpus
    df = df[df.msg.isin(por_id.keys())]
    permitidos = {
        "persona",
        "partido",
        "grupo_parlamentario",
        "institucion",
        "medio",
        "programa",
        "podcast",
    }
    df = df[
        df.ent.str.startswith("t_")
        | df.ent.map(
            lambda e: E.ents_todos.get(e, {}).get("tipo") in permitidos
        )
    ]
    # capa fina: a / b1 (mote) / b2 (cargo) / c
    df["cap"] = np.where(
        df.capa == "a",
        "a",
        np.where(df.via == "apodo", "b1", np.where(df.capa == "b", "b2", "c")),
    )
    # 2026-11-16 (usuario): todas las menciones identificadas (nombre, alias,
    # mote, cargo) cuentan por igual; la capa c (parecido de sentido, deducida
    # solo por el contexto) queda fuera por ahora (precisión medida 22/30 frente
    # a 27-30/30 del resto)
    df = df[df.cap != "c"].copy()
    orden = {"a": 0, "b1": 1, "b2": 2, "c": 3}
    df["o"] = df.cap.map(orden)
    df = df.sort_values(["msg", "ent", "o"]).drop_duplicates(["msg", "ent"])
    print("menciones:", len(df), df.cap.value_counts().to_dict())

    # ---- clasificación existente (llama: tono y valoración)
    tono = {}
    for l in open(
        os.path.join(CLAS, "llm2_llama3.1-8b_todos.jsonl"), encoding="utf8"
    ):
        d = json.loads(l)
        r = d.get("r", {})
        if r.get("tono") in ("hostil", "cordial", "neutro") and r.get(
            "valoracion"
        ) in ("positiva", "negativa", "neutra", "indeterminada"):
            tono[d["id"]] = (r["tono"], r["valoracion"])
    # ---- coordinación sobre el corpus de cuentas (YouTube + X): mismo texto,
    # ráfaga, cuenta nueva
    yx = [m for m in corp if m["f"] in ("yt", "x")]
    altas = {}
    for red, idr, usu, alta in c.execute(
        "SELECT red, id_red, usuario, alta FROM perfil_red WHERE alta IS "
        "NOT NULL"
    ):
        altas[(red, idr)] = alta
        if red == "x" and usu:
            altas[("x", usu)] = alta

    def ts(s):
        return (
            datetime.datetime.strptime(s[:19], "%Y-%m-%dT%H:%M:%S")
            .replace(tzinfo=datetime.timezone.utc)
            .timestamp()
        )

    # v3.2: equivalentes por significado (multilingual-e5, coseno >= 0,94, sin
    # cortesía) entre cuentas distintas en 14 días; las cuentas incluyen la
    # propia (procesos/30_analizar/botlab_casi_iguales.py v3.2 →
    # data/botlab/equivalentes_v32.tsv): repetido = 3 cuentas o más, compartido
    # = 5 o más, ráfaga = 5 o más en 10 minutos. Sin el fichero se usa la
    # versión antigua (idénticos de 30 letras o más)
    _eq = os.path.join(RAIZ, "data/botlab/equivalentes_v32.tsv")
    EQ = {}
    if os.path.exists(_eq):
        for r in csv.DictReader(open(_eq, encoding="utf8"), delimiter="\t"):
            EQ[r["mensaje_id"]] = (
                int(r["cuentas_14d"]),
                int(r["cuentas_10min"]),
            )
        print(
            "equivalentes por significado:",
            len(EQ),
            "mensajes con 2 cuentas o más",
        )
    grupos = collections.defaultdict(list)
    for m in yx:
        k = clave_texto(m["texto"])
        m["_k"] = k
        if len(k) >= 30:
            grupos[(m["f"], k)].append(m)
    compartido, rafaga, repetido = set(), set(), set()
    if EQ:
        for m in yx:
            c14, c10 = EQ.get(m["id"], (1, 1))
            if c14 >= 3:
                repetido.add(m["id"])
            if c14 >= 5:
                compartido.add(m["id"])
            if c10 >= 5:
                rafaga.add(m["id"])
        grupos = {}
    for k, ms in grupos.items():
        aut = {m["autor"] for m in ms}
        if len(aut) >= 3:
            repetido.update(m["id"] for m in ms)
        if len(aut) >= 5:
            compartido.update(m["id"] for m in ms)
            ms2 = sorted(ms, key=lambda m: m["fecha"])
            tt = [ts(m["fecha"]) for m in ms2]
            j = 0
            for i in range(len(ms2)):
                # ventana [tt[i], tt[i]+600]
                fin = i
                while fin + 1 < len(ms2) and tt[fin + 1] - tt[i] <= 600:
                    fin += 1
                if len({m["autor"] for m in ms2[i : fin + 1]}) >= 5:
                    rafaga.update(m["id"] for m in ms2[i : fin + 1])
    nueva = set()
    for m in yx:
        a = (
            altas.get(("youtube", m["autor"]))
            if m["f"] == "yt"
            else altas.get(("x", m["autor"]))
        )
        if a and m["fecha"]:
            try:
                if 0 <= (ts(m["fecha"]) - ts(a)) / 86400 < 30:
                    nueva.add(m["id"])
            except Exception:
                pass
    base = dict(
        n=len(yx),
        repetido=len(repetido) / len(yx),
        compartido=len(compartido) / len(yx),
        rafaga=len(rafaga) / len(yx),
        nueva=len(nueva) / len(yx),
    )
    print("base coordinación:", base)
    # clasificación base
    tb = collections.Counter(tono[m["id"]][0] for m in yx if m["id"] in tono)
    ntb = sum(tb.values())
    base["tono"] = {k: v / ntb for k, v in tb.items()}
    base["clasificados"] = ntb
    # ---- exportar por entidad
    os.makedirs(os.path.join(WEB, "e"), exist_ok=True)
    for f in os.listdir(os.path.join(WEB, "e")):
        os.remove(os.path.join(WEB, "e", f))
    nombres_t = {"t_" + r["id"]: r for r in leer_csv("temas.csv")}
    alias_de = collections.defaultdict(set)
    for k, lst in E.claves.items():
        for x in lst:
            if x["via"] in ("alias", "apodo"):
                alias_de[x["ent"]].add(" ".join(k))
    titulos_v = dict(c.execute("SELECT id, COALESCE(titulo,'') FROM yt_video"))
    vid_canal = dict(
        c.execute("SELECT id, COALESCE(canal_nombre,'') FROM yt_video")
    )
    ult_nombre = {}
    for m in sorted(yx, key=lambda m: m["fecha"] or ""):
        ult_nombre[(m["f"], m["autor"])] = m["nombre"]
    rng = np.random.default_rng(11)
    indice = []
    primero_dia = "2026-10-02"
    # Huella social de quienes citan (2026-11-16, usuario): mediana de los 5
    # ejes del pentágono entre los perfiles que citan a la entidad. Solo se usan
    # las huellas ya publicadas en las fichas (perfiles con el mínimo de
    # mensajes del pentágono); sin dato por perfil. Cada perfil cuenta una vez
    # (no se pondera por número de menciones). Marca poblacional: huella_ref de
    # YouTube (referencia.json). Desde el 2026-11-16 son los 5 ejes del
    # SOCIESCORE (Participación y Coordinación sustituyen a Valoración y
    # Diálogo). Coordinación solo existe con 20 mensajes: la mediana se hace con
    # los perfiles que la tienen.
    EJES_HUELLA = [
        ("variedad", "Variedad"),
        ("tono", "Tono"),
        ("elaboracion", "Elaboración"),
        ("participacion", "Participación"),
        ("amplitud", "Amplitud"),
    ]
    import glob as _glob

    hu_perfil = {}
    for _p in _glob.glob(os.path.join(DATOS, "fichas/*.json")):
        for _f in json.load(open(_p, encoding="utf8")):
            if _f.get("huella"):
                hu_perfil[str(_f["id"]).lower().lstrip("@")] = _f["huella"]
    _ref = (
        json.load(open(os.path.join(DATOS, "referencia.json"), encoding="utf8"))
        .get("huella_ref", {})
        .get("youtube", {})
    )
    for ent, g in df.groupby("ent"):
        n_tot = len(g)
        if n_tot < 10:
            continue
        hom = g[g.flag == "homonimo"]
        g = g[g.flag != "homonimo"]
        if len(g) < 10:
            continue
        info = E.ents_todos.get(ent) or {}
        if ent.startswith("t_"):
            nombre, tipo, desc = nombres_t[ent]["nombre"], "tema", ""
        else:
            nombre, tipo, desc = (
                info["nombre"],
                info["tipo"],
                info.get("desc") or "",
            )
            # sin descripción en la base: el cargo vigente de
            # modelo/botlab/cargos.csv (p. ej. «presidente del Gobierno»)
            if not desc and tipo == "persona":
                desc = CARGO_VIGENTE.get(plano(nombre), "")
        ms = [
            (r.msg, r.cap, r.via, r.clave, r.f, por_id[r.msg], r.flag)
            for r in g.itertuples()
        ]
        # series: diaria (cuentas) y mensual (medios)
        dias = sorted(
            {
                m[5]["fecha"][:10]
                for m in ms
                if m[4] != "bs"
                and m[5]["fecha"]
                and m[5]["fecha"][:10] >= primero_dia
            }
        )
        meses = sorted(
            {m[5]["fecha"][:7] for m in ms if m[4] == "bs" and m[5]["fecha"]}
        )

        def serie(sel, clave, rango):
            d = {k: collections.Counter() for k in ("a", "b1", "b2", "c")}
            for m in ms:
                if sel(m) and m[5]["fecha"]:
                    d[m[1]][m[5]["fecha"][:clave]] += 1
            return d

        d_dia = serie(lambda m: m[4] != "bs", 10, None)
        d_mes = serie(lambda m: m[4] == "bs", 7, None)

        def rango_dias(d0, d1):
            a = datetime.date.fromisoformat(d0)
            b = datetime.date.fromisoformat(d1)
            return [
                (a + datetime.timedelta(i)).isoformat()
                for i in range((b - a).days + 1)
            ]

        def rango_meses(m0, m1):
            y, mo = int(m0[:4]), int(m0[5:])
            out = []
            while (y, mo) <= (int(m1[:4]), int(m1[5:])):
                out.append("%04d-%02d" % (y, mo))
                mo += 1
                if mo > 12:
                    y, mo = y + 1, 1
            return out

        rd = rango_dias(min(dias), max(dias)) if dias else []
        rm = rango_meses(min(meses), max(meses)) if meses else []
        S_dia = {k: [d_dia[k].get(x, 0) for x in rd] for k in d_dia}
        S_mes = {k: [d_mes[k].get(x, 0) for x in rm] for k in d_mes}
        yxm = [m for m in ms if m[4] != "bs"]
        # tono (clasificación existente) entre las menciones de YouTube/X ya
        # clasificadas
        cl = [tono[m[0]] for m in yxm if m[0] in tono]
        tn = collections.Counter(x[0] for x in cl)
        vl = collections.Counter(x[1] for x in cl)
        # quién cita
        aut = collections.Counter((m[4], m[5]["autor"]) for m in yxm)
        top_aut = []
        for (f, a), n in aut.most_common(8):
            nom = ult_nombre.get((f, a)) or a
            # (2026-11-15) sin enlace a la cuenta; el nombre ya es el seudónimo
            # si es un particular
            top_aut.append(
                dict(n=int(n), nombre=nom, red="YouTube" if f == "yt" else "X")
            )
        med = collections.Counter(m[5]["nombre"] for m in ms if m[4] == "bs")
        # motivo de cada día (2026-11-16, usuario): el vídeo de YouTube con más
        # menciones ese día (título, canal; nunca perfiles)
        _pv = collections.defaultdict(collections.Counter)
        for m in yxm:
            if m[4] == "yt" and m[5]["video"] and m[5]["fecha"]:
                _pv[m[5]["fecha"][:10]][m[5]["video"]] += 1
        motivo_dia = {}
        for d_, cn in _pv.items():
            v_, n_ = cn.most_common(1)[0]
            motivo_dia[d_] = dict(
                v=v_,
                t=(titulos_v.get(v_) or "")[:90],
                c=vid_canal.get(v_, ""),
                n=int(n_),
            )
        hs = {}
        for f_, a_ in aut:
            h_ = hu_perfil.get(
                str(ult_nombre.get((f_, a_)) or a_).lower().lstrip("@")
            )
            if h_:
                hs[(f_, a_)] = h_
        huella_citan = None
        if len(hs) >= 5:

            def _eje(k, et):
                v = [h[k] for h in hs.values() if h.get(k) is not None]
                return dict(
                    id=k,
                    et=et,
                    med=round(float(np.median(v)), 1) if len(v) >= 5 else None,
                    n=len(v),
                    ref=_ref.get(k),
                )

            huella_citan = dict(
                n=len(hs), ejes=[_eje(k, et) for k, et in EJES_HUELLA]
            )
        # coordinación entre las menciones
        ids_yx = [m[0] for m in yxm]
        nco = len(ids_yx)
        coord = dict(
            n=nco,
            repetido=sum(i in repetido for i in ids_yx),
            compartido=sum(i in compartido for i in ids_yx),
            rafaga=sum(i in rafaga for i in ids_yx),
            nueva=sum(i in nueva for i in ids_yx),
        )

        # ejemplos: hasta 30 de cuentas (mezcla de capas) y 6 de medios
        def ejemplo(m):
            r = m[5]
            t = ocultar_menciones(limpio(r["texto"]))
            if len(t) > 360:
                cut = t.rfind(" ", 0, 340)
                t = t[: cut if cut > 200 else 340] + "…"
            tt = tono.get(m[0])
            return dict(
                f=m[4],
                capa=m[1],
                via=m[2],
                clave=m[3],
                implicito=(m[6] == "implicito") if len(m) > 6 else False,
                fecha=r["fecha"],
                autor=(r["nombre"] if m[4] != "bs" else r["nombre"]),
                texto=t,
                url=r["url"] if r.get("pub") else None,
                tono=tt[0] if tt else None,
                val=tt[1] if tt else None,
            )

        ejs = []
        for cap in ("a", "b1", "b2", "c"):
            pool = [
                m
                for m in yxm
                if m[1] == cap
                and 30 <= len(m[5]["texto"]) <= 600
                and (m[5]["nombre"] != "")
            ]
            if pool:
                rng.shuffle(pool)
                seen = set()
                sel = []
                for m in pool:
                    if m[5]["autor"] in seen:
                        continue
                    seen.add(m[5]["autor"])
                    sel.append(m)
                    if len(sel) >= 8:
                        break
                ejs += sel
        bs = [m for m in ms if m[4] == "bs" and 30 <= len(m[5]["texto"]) <= 600]
        rng.shuffle(bs)
        ejs += bs[:6]
        # homónimos: unos pocos para que se vea el aviso
        if len(hom):
            for r in hom.sample(min(3, len(hom)), random_state=1).itertuples():
                ejs.append(
                    (
                        r.msg,
                        r.cap,
                        r.via,
                        r.clave,
                        r.f,
                        por_id[r.msg],
                        "homonimo",
                    )
                )
        ejemplos = []
        for m in ejs:
            e = ejemplo(m[:7] if len(m) == 7 else m[:6])
            if len(m) > 7 or (len(m) == 7 and m[6] == "homonimo"):
                e["homonimo"] = True
            ejemplos.append(e)
        n_cap = {k: int((g.cap == k).sum()) for k in ("a", "b1", "b2", "c")}
        n_f = {k: int((g.f == k).sum()) for k in ("yt", "x", "bs")}
        n_impl = int(((g.cap == "b2") & (g.flag == "implicito")).sum())
        al = sorted(alias_de.get(ent, []))
        ficha = dict(
            id=ent,
            nombre=nombre,
            tipo=tipo,
            desc=desc,
            qid=info.get("qid") if info else None,
            n=n_cap,
            n_total=int(len(g)),
            n_homonimo=int(len(hom)),
            n_implicito=n_impl,
            fuente=n_f,
            dias=rd,
            serie_dia=S_dia,
            meses=rm,
            serie_mes=S_mes,
            tono=dict(n=len(cl), tono=dict(tn), valoracion=dict(vl)),
            autores=top_aut,
            medios=[dict(nombre=k, n=int(v)) for k, v in med.most_common(6)],
            coordinacion=coord,
            huella=huella_citan,
            motivo=motivo_dia,
            ejemplos=ejemplos,
        )
        with open(
            os.path.join(WEB, "e", "%s.json" % ent), "w", encoding="utf8"
        ) as f:
            json.dump(ficha, f, ensure_ascii=False, separators=(",", ":"))
        indice.append(
            [
                ent,
                nombre,
                tipo,
                int(len(g)),
                n_cap["a"],
                n_cap["b1"] + n_cap["b2"],
                n_cap["c"],
                desc[:80],
                al[:12],
            ]
        )
    indice.sort(key=lambda r: -r[3])
    base["generado"] = datetime.datetime.now(datetime.timezone.utc).strftime(
        "%Y-%m-%dT%H:%M:%SZ"
    )
    base["corpus"] = dict(
        yt=sum(m["f"] == "yt" for m in corp),
        x=sum(m["f"] == "x" for m in corp),
        bs=sum(m["f"] == "bs" for m in corp),
    )
    prec = os.path.join(MOD, "precision_menciones.json")
    with open(os.path.join(WEB, "indice.json"), "w", encoding="utf8") as f:
        json.dump(
            dict(
                base=base,
                entes=indice,
                precision=json.load(open(prec, encoding="utf8"))
                if os.path.exists(prec)
                else None,
            ),
            f,
            ensure_ascii=False,
            separators=(",", ":"),
        )
    # postura hacia cada entidad (2026-11-16): estimación con una muestra
    # clasificada por Opus 5.5 (procesos/30_analizar/api_postura.py), con margen
    # y n
    _pp = os.path.join(
        RAIZ, "data/botlab/postura/api_informe_entes_opus-5-5.json"
    )
    if os.path.exists(_pp):
        _d = json.load(open(_pp, encoding="utf8"))["entes"]
        json.dump(
            {
                k: dict(
                    n=v["n"],
                    universo=v["universo"],
                    reparto=v["reparto"],
                    margen=v["margen"],
                )
                for k, v in _d.items()
            },
            open(os.path.join(WEB, "postura.json"), "w", encoding="utf8"),
            ensure_ascii=False,
        )
    print("entidades exportadas:", len(indice))


if __name__ == "__main__":
    et = sys.argv[1] if len(sys.argv) > 1 else "detectar"
    {
        "detectar": etapa_detectar,
        "embeber": etapa_embeber,
        "semantica": etapa_semantica,
        "exportar": etapa_exportar,
    }[et]()
