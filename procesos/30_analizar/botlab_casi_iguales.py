#!/usr/bin/env python3
"""SOCIAL-LAB · mensajes equivalentes entre cuentas distintas (SOCIESCORE v3.2,
eje Independencia y coordinación de citas; regla:independencia-v3.2;
asistente:claude, sin verificar).

Corpus: comentarios de YouTube (sin vídeos de videos_fuera.csv) y publicaciones
de X. Mensaje con texto = no es solo emojis y tiene 3 palabras o más
(regla:sociescore-v3.2); los demás no entran (se miden en Participación; mapa en
modelo/botlab/emojis_clase.csv). Dos señales entre cuentas distintas y en
ventana móvil de ±14 días:
- literal (v3.1): Jaccard >= 0,6 entre 5-gramas de caracteres (MinHash 64
  funciones, 16 bandas de 4), texto de 25 letras o más.
- semántica (v3.2): embeddings locales (intfloat/multilingual-e5-base, GPU,
  fp16) de cada FRASE con 4 palabras con contenido o más
(lo citado entre comillas y las frases casi iguales al título del vídeo no
cuentan; «gracias», «totalmente de acuerdo» quedan fuera por corto). Una frase
es equivalente a otra si su coseno >= TAU (salvo cortesía, elogio genérico,
pésame y saludos: modelo/botlab/cortesia.txt). El mensaje cuenta si alguna de
sus frases tiene equivalentes en MIN_CUENTAS - 1 cuentas más. Salidas:
SALIDA.tsv (autor, mensajes, con_texto, solo_emoji, casi_lit, casi_sem, casi =
unión por mensaje) y, junto a él, equivalentes_v32.tsv (mensaje_id, grupo,
cuentas_14d, cuentas_10min) para los mensajes con equivalente en otra cuenta.
Solo lee la base (RO). Uso: CUDA_VISIBLE_DEVICES=1 .venv/bin/python -I
procesos/30_analizar/botlab_casi_iguales.py [SALIDA.tsv] [TAU] [MIN_CUENTAS]
[cache.npz]"""

import collections, csv, datetime, os, pickle, re, sqlite3, sys, unicodedata
import numpy as np

RAIZ = os.environ.get("REALIDAD_RAIZ") or os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
VENTANA, RAFAGA = 14 * 86400, 600
UMBRAL, MIN_LETRAS = 0.6, 25
NPERM, BANDAS, FILAS = 64, 16, 4
TAU, MIN_CUENTAS = 0.94, 3
MIN_PAL_TEXTO, MIN_PAL_CONT = 3, 4
MODELO = "intfloat/multilingual-e5-base"
VACIAS = set(
    """de la que el en y a los se del las un por con no una su para es al lo \
como mas o pero sus le ya este si porque esta entre cuando muy sin sobre
tambien me hasta hay donde quien desde todo nos durante todos uno les ni \
contra otros ese eso ante ellos e esto mi antes algunos unos yo otro otras
otra tanto esa estos mucho quienes nada muchos cual poco ella estar estas \
algunas algo nosotros mis tu te ti tus ellas nosotras vosotros vosotras
os son soy eres somos fue ser era han ha he hemos estan estoy estamos va van \
voy vamos tiene tienen tengo tenemos hace hacen puede pueden
gracias bien asi menos solo toda todas pues aqui alli ahi""".split()
)


def norm(t):
    t = re.sub(r"https?://\S+|@\S+", " ", t.lower())
    t = unicodedata.normalize("NFD", t)
    t = "".join(c for c in t if unicodedata.category(c) != "Mn")
    return re.sub(r"\s+", " ", re.sub(r"[^a-z0-9 ]+", " ", t)).strip()


def cont(x):
    return [w for w in norm(x).split() if len(w) >= 3 and w not in VACIAS]


def tsof(f):
    return (
        datetime.datetime.strptime(f[:19], "%Y-%m-%dT%H:%M:%S")
        .replace(tzinfo=datetime.timezone.utc)
        .timestamp()
    )


def main():
    import emoji, torch

    out = (
        sys.argv[1]
        if len(sys.argv) > 1
        else os.path.join(RAIZ, "data/botlab/casi_iguales_v32.tsv")
    )
    tau = float(sys.argv[2]) if len(sys.argv) > 2 else TAU
    kmin = int(sys.argv[3]) if len(sys.argv) > 3 else MIN_CUENTAS
    cache = sys.argv[4] if len(sys.argv) > 4 else None
    fuera = {
        r["video_id"]
        for r in csv.DictReader(
            open(
                os.path.join(RAIZ, "modelo/botlab/videos_fuera.csv"),
                encoding="utf8",
            )
        )
    }
    c = sqlite3.connect(
        "file:" + os.path.join(RAIZ, "data/realidad.sqlite") + "?mode=ro",
        uri=True,
    )
    tit = {
        i: set(cont(t or ""))
        for i, t in c.execute("SELECT id, titulo FROM yt_video")
    }
    filas = [
        (i, "yt", a, t, f, v)
        for i, v, a, t, f in c.execute(
            "SELECT id, video_id, autor_yt, texto, publicado_en FROM "
            "yt_comentario WHERE autor_yt IS NOT NULL AND "
            "desaparecido_en IS NULL AND texto IS NOT NULL"
        )
        if v not in fuera
    ]
    # X con las MISMAS claves que R/botlab.R: mensaje = publicacion.uri_red y
    # autor = perfil_red.id_red (JOIN por usuario)
    filas += [
        (i, "x", a, t, f, None)
        for i, a, t, f in c.execute(
            "SELECT p.uri_red, r.id_red, p.texto, p.publicado_en FROM "
            "publicacion p JOIN perfil_red r ON r.red = 'x' AND "
            "r.usuario = p.autor_red WHERE p.red = 'x' AND p.texto IS "
            "NOT NULL"
        )
    ]
    total = collections.Counter(r[2] for r in filas)
    con_texto, solo_emoji = collections.Counter(), collections.Counter()
    msgs = []  # (id, autor, ts, texto_limpio, norm, vid)
    for id_, red, a, t, f, vid in filas:
        sin = emoji.replace_emoji(t, " ")
        n = norm(sin)
        if (
            len([w for w in n.split() if len(w) >= 2 and not w.isdigit()])
            < MIN_PAL_TEXTO
        ):
            if sin != t:
                solo_emoji[a] += 1
            continue
        con_texto[a] += 1
        try:
            ts = tsof(f)
        except Exception:
            continue
        msgs.append(
            (id_, a, ts, re.sub(r"https?://\S+|@\S+", " ", sin).strip(), n, vid)
        )
    print(
        "mensajes:",
        len(filas),
        "con texto:",
        len(msgs),
        "sin texto/solo emoji:",
        len(filas) - sum(con_texto.values()),
        flush=True,
    )
    # ---- literal
    rng = np.random.default_rng(7)
    A = rng.integers(1, 2**31 - 1, NPERM, dtype=np.int64)
    B = rng.integers(0, 2**31 - 1, NPERM, dtype=np.int64)
    P = 2**31 - 1
    lit_idx = [i for i, m in enumerate(msgs) if len(m[4]) >= MIN_LETRAS]
    sets = {
        i: {
            hash(msgs[i][4][k : k + 5]) & 0x7FFFFFFF
            for k in range(len(msgs[i][4]) - 4)
        }
        for i in lit_idx
    }
    sig = np.empty((len(lit_idx), NPERM), dtype=np.int64)
    for r, i in enumerate(lit_idx):
        x = np.fromiter(sets[i], dtype=np.int64)
        sig[r] = ((A[:, None] * x[None, :] + B[:, None]) % P).min(axis=1)
    lit = set()
    for b in range(BANDAS):
        cub = collections.defaultdict(list)
        for r, i in enumerate(lit_idx):
            cub[sig[r, b * FILAS : (b + 1) * FILAS].tobytes()].append(i)
        for ids in cub.values():
            if len(ids) < 2:
                continue
            ids.sort(key=lambda i: msgs[i][2])
            for k, i in enumerate(ids):
                if i in lit and len(ids) > 200:
                    continue
                for j in ids[max(0, k - 40) : k] + ids[k + 1 : k + 41]:
                    if (
                        msgs[j][1] == msgs[i][1]
                        or abs(msgs[j][2] - msgs[i][2]) > VENTANA
                    ):
                        continue
                    if (
                        len(sets[i] & sets[j]) / len(sets[i] | sets[j])
                        >= UMBRAL
                    ):
                        lit.add(i)
                        lit.add(j)
                        break
    print("literal:", len(lit), flush=True)
    # ---- unidades semánticas (frases)
    U, UM = [], []
    for i, m in enumerate(msgs):
        sin_cita = re.sub(r"(«[^»]*»|“[^”]*”|\"[^\"]*\")", " ", m[3])
        tt = tit.get(m[5], set())
        for x in (z.strip() for z in re.split(r"[.!?\n;]+", sin_cita)):
            w = cont(x)
            if len(w) < MIN_PAL_CONT:
                continue
            if tt and sum(1 for y in w if y in tt) / len(w) >= 0.6:
                continue
            U.append(x[:400])
            UM.append(i)
    UM = np.array(UM)
    N = len(U)
    print("frases:", N, "de", len(set(UM.tolist())), "mensajes", flush=True)
    if cache and os.path.exists(cache):
        E = torch.from_numpy(np.load(cache)["e"]).cuda()
    else:
        from transformers import AutoTokenizer, AutoModel

        tok = AutoTokenizer.from_pretrained(MODELO)
        mod = AutoModel.from_pretrained(MODELO).half().cuda().eval()
        orden = sorted(range(N), key=lambda k: len(U[k]))
        E = torch.empty((N, 768), dtype=torch.float16, device="cuda")
        with torch.no_grad():
            for s in range(0, N, 512):
                ks = orden[s : s + 512]
                b = tok(
                    ["query: " + U[k] for k in ks],
                    padding=True,
                    truncation=True,
                    max_length=64,
                    return_tensors="pt",
                ).to("cuda")
                m_ = b["attention_mask"].unsqueeze(-1)
                v = (mod(**b).last_hidden_state * m_).sum(1) / m_.sum(1)
                E[torch.tensor(ks, device="cuda")] = (
                    torch.nn.functional.normalize(v.float(), dim=-1).half()
                )
        del mod
        if cache:
            np.savez(cache, e=E.cpu().numpy())
    # filtro de cortesía (regla pública): las frases que encajan en
    # modelo/botlab/cortesia.txt no cuentan como equivalentes
    rx = [
        re.compile(l.strip())
        for l in open(
            os.path.join(RAIZ, "modelo/botlab/cortesia.txt"), encoding="utf8"
        )
        if l.strip() and not l.startswith("#")
    ]
    cort = np.array([any(r.search(norm(x)) for r in rx) for x in U])
    print("frases de cortesía excluidas:", int(cort.sum()), flush=True)
    # vector nulo: coseno 0, nunca equivalente
    E[torch.from_numpy(cort).cuda()] = 0
    ts = np.array([msgs[i][2] for i in UM])
    o = np.argsort(ts, kind="stable")
    ts_o = ts[o]
    aut = {a: k for k, a in enumerate(sorted(total))}
    au = np.array([aut[msgs[i][1]] for i in UM])[o]
    Eo = E[torch.from_numpy(o).cuda()]
    au_t = torch.from_numpy(au).cuda()
    ts_t = torch.from_numpy(ts_o).cuda()
    nA = len(aut)
    TAUS = sorted({0.92, 0.93, 0.94, 0.95, 0.96, tau})
    cnt = torch.zeros((N, len(TAUS)), dtype=torch.int32, device="cuda")
    c10 = torch.zeros(N, dtype=torch.int32, device="cuda")
    # unidad equivalente más antigua (posición temporal)
    rep = torch.arange(N, device="cuda")
    CH = 128
    with torch.no_grad():
        for s in range(0, N, CH):
            e_ = min(N, s + CH)
            lo = int(np.searchsorted(ts_o, ts_o[s] - VENTANA, "left"))
            hi = int(np.searchsorted(ts_o, ts_o[e_ - 1] + VENTANA, "right"))
            S = Eo[s:e_] @ Eo[lo:hi].T
            dt = (ts_t[s:e_, None] - ts_t[None, lo:hi]).abs()
            base = (au_t[s:e_, None] != au_t[None, lo:hi]) & (dt <= VENTANA)
            for q, tq in enumerate(TAUS):
                m_ = base & (S >= tq)
                r, cc = m_.nonzero(as_tuple=True)
                if len(r):
                    key = torch.unique(r.long() * nA + au_t[lo:hi][cc].long())
                    cnt[s:e_, q] += torch.bincount(
                        key // nA, minlength=e_ - s
                    ).int()
                if tq == tau:
                    if len(r):
                        pos = (cc + lo).long()
                        mn = torch.full(
                            (e_ - s,), N, dtype=torch.long, device="cuda"
                        ).scatter_reduce(0, r, pos, "amin")
                        rep[s:e_] = torch.minimum(rep[s:e_], mn)
                    r2, c2 = (m_ & (dt <= RAFAGA)).nonzero(as_tuple=True)
                    if len(r2):
                        key = torch.unique(
                            r2.long() * nA + au_t[lo:hi][c2].long()
                        )
                        c10[s:e_] += torch.bincount(
                            key // nA, minlength=e_ - s
                        ).int()
    inv = np.empty(N, dtype=int)
    inv[o] = np.arange(N)
    # en el orden de U
    Cu = cnt.cpu().numpy()[inv]
    C10 = c10.cpu().numpy()[inv]
    REP = rep.cpu().numpy()[inv]
    qi = TAUS.index(tau)
    sem = {int(UM[k]) for k in range(N) if Cu[k, qi] >= kmin - 1}
    print(
        "semántica tau=%.2f, %d cuentas: %d mensajes" % (tau, kmin, len(sem)),
        flush=True,
    )
    uni = lit | sem
    cl, cs, cu = (
        collections.Counter(msgs[i][1] for i in s) for s in (lit, sem, uni)
    )
    with open(out, "w", encoding="utf8") as f:
        f.write(
            "autor\tmensajes\tcon_texto\tsolo_emoji\tcasi_lit\tcasi_sem\tcasi\n"
        )
        for a, n in total.items():
            f.write(
                "%s\t%d\t%d\t%d\t%d\t%d\t%d\n"
                % (
                    a,
                    n,
                    con_texto.get(a, 0),
                    solo_emoji.get(a, 0),
                    cl.get(a, 0),
                    cs.get(a, 0),
                    cu.get(a, 0),
                )
            )
    # por mensaje: grupo = id del mensaje más antiguo con una frase equivalente
    # (no transitivo)
    with open(
        os.path.join(
            os.path.dirname(os.path.abspath(out)), "equivalentes_v32.tsv"
        ),
        "w",
        encoding="utf8",
    ) as f:
        f.write("mensaje_id\tgrupo\tcuentas_14d\tcuentas_10min\n")
        mejor = {}
        for k in range(N):
            if Cu[k, qi] < 1:
                continue
            i = int(UM[k])
            if i not in mejor or Cu[k, qi] > Cu[mejor[i], qi]:
                mejor[i] = k
        for i, k in mejor.items():
            g = msgs[int(UM[o[REP[k]]])][0] if REP[k] < N else msgs[i][0]
            f.write(
                "%s\t%s\t%d\t%d\n"
                % (msgs[i][0], g, int(Cu[k, qi]) + 1, int(C10[k]) + 1)
            )
    print(
        "unión:",
        len(uni),
        "cuentas con alguno:",
        len(cu),
        "->",
        out,
        flush=True,
    )
    if cache:
        np.savez(
            cache.replace(".npz", "_cnt.npz"),
            Cu=Cu,
            UM=UM,
            taus=np.array(TAUS),
            C10=C10,
            REP=REP,
            o=o,
        )
        pickle.dump(
            (msgs, U, UM, total, dict(con_texto), dict(solo_emoji), lit),
            open(cache.replace(".npz", "_msgs.pkl"), "wb"),
        )


if __name__ == "__main__":
    main()
