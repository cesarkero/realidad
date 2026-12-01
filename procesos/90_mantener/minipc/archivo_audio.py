#!/usr/bin/env python3
"""Archivo de audio ya transcrito en el mini PC.

Mueve audios de fuentes/MEDIOS/ a la carpeta MINIPC_ARCHIVO del servidor (misma
ruta relativa) sin dejar enlace y solo tras verificar su sha256 en destino. Base
de datos solo en lectura. Sin claves.

python3 -I procesos/90_mantener/minipc/archivo_audio.py inventario   #
manifiesto data/medios/_archivo_minipc.csv (+ _excluidos.csv) python3 -I
procesos/90_mantener/minipc/archivo_audio.py copiar       # rsync por tandas
python3 -I procesos/90_mantener/minipc/archivo_audio.py verificar    # sha256sum
remoto vs manifiesto python3 -I procesos/90_mantener/minipc/archivo_audio.py
borrar       # re-comprueba sha remoto y local antes de cada borrado python3 -I
procesos/90_mantener/minipc/archivo_audio.py todo Recuperar:
procesos/90_mantener/minipc/traer_audio.sh <ruta_relativa|pie_xxxx>"""

import csv, collections, glob, hashlib, os, re, sqlite3, subprocess, sys, time

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..", "..")
)
MEDIOS = os.path.join(RAIZ, "fuentes", "MEDIOS")
MAN = os.path.join(RAIZ, "data", "medios", "_archivo_minipc.csv")
EXC = os.path.join(RAIZ, "data", "medios", "_archivo_minipc_excluidos.csv")
# alias ssh y carpeta remota (relativa al home): procesos/local.env.sh
sys.path.insert(0, os.path.join(RAIZ, "procesos"))
from local_env import local  # noqa: E402

SSH = local("MINIPC_SSH")  # vacío = no se hace nada
DEST = local("MINIPC_ARCHIVO", "archivo_realidad/MEDIOS")
AUDIO = (".opus", ".mp3", ".m4a", ".mp4", ".webm", ".ogg", ".aac", ".wav")
COLS = [
    "ruta_relativa",
    "bytes",
    "sha256",
    "sha256_base",
    "transcripcion_id",
    "fecha_copia",
    "destino",
    "verificado_remoto",
    "borrado_local",
    "nota",
]
HORAS = 48
BW = "40000"  # KB/s


def sha(p):
    h = hashlib.sha256()
    with open(p, "rb") as f:
        for b in iter(lambda: f.read(1 << 20), b""):
            h.update(b)
    return h.hexdigest()


def ahora():
    return time.strftime("%Y-%m-%dT%H:%M:%S")


def log(*a):
    print(ahora(), *a, flush=True)


def leer_man():
    return (
        list(csv.DictReader(open(MAN, encoding="utf-8")))
        if os.path.exists(MAN)
        else []
    )


def escribir_man(filas):
    tmp = MAN + ".tmp"
    with open(tmp, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, COLS)
        w.writeheader()
        w.writerows(filas)
    os.replace(tmp, MAN)


def pendientes_rehacer(c):
    """Fuentes en listas de retranscripción sin «rehecha_fin» posterior a la
    lista (conservador: siempre, haya proceso o no)."""
    fin = collections.defaultdict(str)
    for (
        fid,
        t,
    ) in c.execute("""SELECT t.fuente_id, MAX(h.momento) FROM historial h
                       JOIN transcripcion t ON t.id = h.registro_id
                       WHERE h.tabla = 'transcripcion'
                       AND h.accion = 'rehecha_fin' GROUP BY 1"""):
        fin[fid] = t or ""
    pend = set()
    for lst in glob.glob(
        os.path.join(RAIZ, "data", "medios", "rehacer", "*.csv")
    ):
        desde = time.strftime(
            "%Y-%m-%d %H:%M:%S", time.gmtime(os.path.getmtime(lst))
        )
        try:
            for r in csv.DictReader(open(lst, encoding="utf-8")):
                fid = r.get("fuente_id")
                if fid and fin[fid].replace("T", " ")[:19] < desde:
                    pend.add(fid)
        except (OSError, csv.Error):
            pass
    return pend


def inventario():
    c = sqlite3.connect(
        f"file:{RAIZ}/data/realidad.sqlite?mode=ro", uri=True, timeout=120
    )
    pieza = {
        r[0]: r[1:]
        for r in c.execute("SELECT id, fuente_id, estado FROM pieza")
    }
    fuente = {
        r[0]: r[1:]
        for r in c.execute("SELECT id, ruta_archivo, sha256 FROM fuente")
    }
    tra = collections.defaultdict(list)
    for tid, fid, d in c.execute(
        "SELECT id, fuente_id, diarizada FROM transcripcion"
    ):
        tra[fid].append((tid, d))
    nube = (
        {
            r[0]
            for r in c.execute(
                "SELECT fuente_id FROM nube_lote WHERE estado = 'subida'"
            )
        }
        if c.execute(
            "SELECT 1 FROM sqlite_master WHERE name='nube_lote'"
        ).fetchone()
        else set()
    )
    pend = pendientes_rehacer(c)
    lim = time.time() - HORAS * 3600
    previo = {r["ruta_relativa"]: r for r in leer_man()}
    filas, exc = [], []
    for dp, dn, fn in os.walk(MEDIOS):
        for n in fn:
            if not n.lower().endswith(AUDIO):
                if re.search(
                    r"\.(opus|m4a|mp3|mp4|webm|ogg|aac|wav)\.(part|insyncdl|"
                    r"tmp|ytdl)|\.insyncdl$|\.part$",
                    n.lower(),
                ):
                    exc.append(
                        (
                            os.path.relpath(os.path.join(dp, n), MEDIOS),
                            "parcial/insyncdl",
                        )
                    ) if False else None
                continue
            p = os.path.join(dp, n)
            rel = os.path.relpath(p, MEDIOS)
            if os.path.islink(p) or not os.path.isfile(p):
                exc.append((rel, "enlace simbólico (ya aligerado a wdrives)"))
                continue
            m = re.match(r"(pie_[0-9a-f]{16})", n)
            pid = m.group(1) if m else None
            if pid not in pieza:
                exc.append((rel, "no es una pieza de la base"))
                continue
            fid, est = pieza[pid]
            if not fid or fid not in fuente:
                exc.append((rel, "pieza sin fuente"))
                continue
            if est != "capturada":
                exc.append((rel, f"pieza en estado {est}"))
                continue
            ruta_reg = fuente[fid][0] or ""
            if os.path.realpath(ruta_reg) != os.path.realpath(p):
                exc.append(
                    (rel, "no es el archivo registrado en fuente.ruta_archivo")
                )
                continue
            if fid in nube:
                exc.append((rel, "subida a la nube pendiente"))
                continue
            ts = tra.get(fid)
            if not ts:
                exc.append((rel, "sin transcripción"))
                continue
            if not all(d for _, d in ts):
                exc.append((rel, "transcripción sin voces (diarizada=0)"))
                continue
            if fid in pend:
                exc.append(
                    (rel, "pendiente de retranscribir (lista de rehacer)")
                )
                continue
            if os.path.getmtime(p) > lim:
                exc.append((rel, f"modificado hace menos de {HORAS} h"))
                continue
            if os.path.exists(p + ".part") or os.path.exists(p + ".insyncdl"):
                exc.append((rel, "parcial junto al archivo"))
                continue
            filas.append((rel, p, fid, "|".join(t for t, _ in ts)))
    log(f"candidatos {len(filas)}, excluidos {len(exc)}; calculando sha256...")
    out = []
    for i, (rel, p, fid, tids) in enumerate(sorted(filas), 1):
        b = os.path.getsize(p)
        r = previo.get(rel)
        h = (
            r["sha256"]
            if r and r["bytes"] == str(b) and r["sha256"]
            else sha(p)
        )
        base = fuente[fid][1] or ""
        nota = ""
        if base and base != h:
            nota = "sha256 distinto del de la base: no se mueve"
        out.append(
            {
                "ruta_relativa": rel,
                "bytes": b,
                "sha256": h,
                "sha256_base": base,
                "transcripcion_id": tids,
                "fecha_copia": r["fecha_copia"] if r else "",
                "destino": "" if nota else f"{SSH}:~/{DEST}/{rel}",
                "verificado_remoto": r["verificado_remoto"]
                if r and not nota
                else ("no"),
                "borrado_local": r["borrado_local"] if r else "",
                "nota": nota,
            }
        )
        if i % 200 == 0:
            log(f"  sha {i}/{len(filas)}")
    escribir_man(out)
    with open(EXC, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["ruta_relativa", "motivo"])
        w.writerows(sorted(exc))
    res = collections.Counter(m for _, m in exc)
    log(
        "manifiesto:",
        len(out),
        "filas,",
        round(sum(int(o["bytes"]) for o in out) / 1e9, 2),
        "GB;",
        sum(1 for o in out if o["nota"]),
        "con sha distinto de la base",
    )
    for m, k in res.most_common():
        log("  excluidos:", k, m)


def copiar():
    filas = [r for r in leer_man() if r["destino"] and not r["borrado_local"]]
    pend = [r for r in filas if not r["fecha_copia"]]
    log(f"copiar: {len(pend)} pendientes de {len(filas)}")
    for i in range(0, len(pend), 150):
        lote = pend[i : i + 150]
        lista = os.path.join(MEDIOS, ".archivo_minipc_lote.txt")
        open(lista, "w", encoding="utf-8").write(
            "\n".join(r["ruta_relativa"] for r in lote) + "\n"
        )
        st = subprocess.call(
            [
                "rsync",
                "-a",
                "--partial",
                f"--bwlimit={BW}",
                "--files-from=" + lista,
                "-e",
                "ssh",
                MEDIOS + "/",
                f"{SSH}:{DEST}/",
            ]
        )
        if st != 0:
            log(
                "rsync salió con",
                st,
                "(se reintenta en la siguiente ejecución)",
            )
            continue
        t = ahora()
        for r in lote:
            r["fecha_copia"] = t
        todos = {r["ruta_relativa"]: r for r in leer_man()}
        for r in lote:
            todos[r["ruta_relativa"]]["fecha_copia"] = t
        escribir_man(list(todos.values()))
        log(f"  copiadas {min(i + 150, len(pend))}/{len(pend)}")
    if os.path.exists(os.path.join(MEDIOS, ".archivo_minipc_lote.txt")):
        os.remove(os.path.join(MEDIOS, ".archivo_minipc_lote.txt"))


def sha_remoto_lote(rels):
    """sha256sum remoto de varios archivos; devuelve {rel: sha|None}."""
    ent = "\n".join(rels) + "\n"
    r = subprocess.run(
        [
            "ssh",
            SSH,
            f"cd ~/{DEST} && xargs -d '\\n' -r -n 50 sha256sum -- 2>/dev/null",
        ],
        input=ent,
        capture_output=True,
        text=True,
    )
    out = {x: None for x in rels}
    for ln in r.stdout.splitlines():
        h, _, n = ln.partition("  ")
        if n in out:
            out[n] = h
    return out


def verificar():
    filas = leer_man()
    cand = [
        r
        for r in filas
        if r["fecha_copia"] and r["destino"] and r["verificado_remoto"] != "sí"
    ]
    log(f"verificar: {len(cand)} archivos")
    ok = mal = 0
    for i in range(0, len(cand), 100):
        lote = cand[i : i + 100]
        rem = sha_remoto_lote([r["ruta_relativa"] for r in lote])
        for r in lote:
            if rem.get(r["ruta_relativa"]) == r["sha256"]:
                r["verificado_remoto"] = "sí"
                ok += 1
            else:
                r["verificado_remoto"] = "no"
                r["nota"] = "sha256 remoto no coincide o falta"
                mal += 1
        todos = {x["ruta_relativa"]: x for x in leer_man()}
        for r in lote:
            todos[r["ruta_relativa"]].update(r)
        escribir_man(list(todos.values()))
        log(f"  {min(i + 100, len(cand))}/{len(cand)} (sí {ok}, no {mal})")


def borrar():
    c = sqlite3.connect(
        f"file:{RAIZ}/data/realidad.sqlite?mode=ro", uri=True, timeout=120
    )
    fuente_de = {}
    for r in c.execute("SELECT p.id, p.fuente_id FROM pieza p"):
        fuente_de[r[0]] = r[1]
    pend = pendientes_rehacer(c)
    filas = leer_man()
    n = b = 0
    for r in filas:
        if r["verificado_remoto"] != "sí" or r["borrado_local"]:
            continue
        p = os.path.join(MEDIOS, r["ruta_relativa"])
        if not os.path.isfile(p) or os.path.islink(p):
            r["nota"] = "no estaba en local al borrar"
            continue
        m = re.match(r"(pie_[0-9a-f]{16})", os.path.basename(p))
        if m and fuente_de.get(m.group(1)) in pend:
            r["nota"] = "entró en lista de retranscribir: no se borra"
            continue
        if (
            os.path.getsize(p) != int(r["bytes"])
            or os.path.getmtime(p) > time.time() - 3600 * HORAS
        ):
            r["nota"] = "cambió en local: no se borra"
            continue
        rem = sha_remoto_lote([r["ruta_relativa"]])[r["ruta_relativa"]]
        if rem != r["sha256"] or sha(p) != r["sha256"]:
            r["verificado_remoto"] = "no"
            r["nota"] = "sha256 no coincide al borrar: se conserva"
            continue
        os.remove(p)
        r["borrado_local"] = ahora()
        n += 1
        b += int(r["bytes"])
        if n % 100 == 0:
            escribir_man(filas)
            log(f"  borrados {n} ({b / 1e9:.1f} GB)")
    escribir_man(filas)
    log(f"borrados {n} archivos, {b / 1e9:.2f} GB")


if __name__ == "__main__":
    a = sys.argv[1] if len(sys.argv) > 1 else ""
    if not SSH and a:  # también inventario: anota el destino
        sys.exit(
            "falta MINIPC_SSH en procesos/local.env.sh (plantilla: "
            "local.env.ejemplo.sh): no se hace nada"
        )
    if a == "inventario":
        inventario()
    elif a == "copiar":
        copiar()
    elif a == "verificar":
        verificar()
    elif a == "borrar":
        borrar()
    elif a == "todo":
        inventario()
        copiar()
        verificar()
        borrar()
    else:
        print(__doc__)
