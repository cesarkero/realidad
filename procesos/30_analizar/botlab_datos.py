"""SOCIAL-LAB · datos personales de terceros en los mensajes
(regla:botlab-datos-personales-v1).

Lee las mismas reglas públicas que R/botlab_datos.R
(modelo/botlab/datos_personales*.csv|txt) y da dos cosas: `retirar(texto)`
(texto con cada dato como «[dato personal retirado]», para todo lo que se
publica) y `hallazgos(texto)` (tipos y tramos, para el indicador). Los mensajes
originales se guardan (pruebas: procesos/90_mantener/botlab_pruebas.R); no se
publican. No cambiar una versión sin la otra."""

import csv, os, re, unicodedata

MARCA = "[dato personal retirado]"
_DIR = os.path.join(
    os.path.dirname(os.path.realpath(__file__)), "..", "..", "modelo", "botlab"
)


def _leer(nombre):
    with open(os.path.join(_DIR, nombre), encoding="utf8", newline="") as f:
        return list(csv.DictReader(f))


REGLAS = [
    dict(r, rx=re.compile(r["regex"])) for r in _leer("datos_personales.csv")
]
EXCLUIR = [
    (e["tipo"], re.compile(e["regex"]))
    for e in _leer("datos_personales_excluir.csv")
]
CONTEXTO = {}
for _l in open(
    os.path.join(_DIR, "datos_personales_contexto.txt"), encoding="utf8"
):
    _l = _l.rstrip("\n")
    if _l and not _l.startswith("#"):
        _g, _p = _l.split("\t", 1)
        CONTEXTO[_g] = re.compile(_p)


def _valida(v, s):
    z = re.sub(r"[ -]", "", s).upper()
    if v in ("dni", "nie"):
        pre = {"X": "0", "Y": "1", "Z": "2"}
        num = pre[z[0]] + z[1:-1] if z[0] in pre else z[:-1]
        return (
            num.isdigit() and z[-1] == "TRWAGMYFPDXBNJZSQVHLCKE"[int(num) % 23]
        )
    if v == "luhn":
        d = [int(c) for c in z if c.isdigit()][::-1]
        return (
            len(d) >= 13
            and sum(
                c if i % 2 == 0 else (c * 2 - 9 if c > 4 else c * 2)
                for i, c in enumerate(d)
            )
            % 10
            == 0
        )
    if v == "iban":
        if not 15 <= len(z) <= 34:
            return False
        q = z[4:] + z[:4]
        return int("".join(str(int(c, 36)) for c in q)) % 97 == 1
    return True


def hallazgos(x):
    """Lista de (regla, tipo, ini, fin) con fin exclusivo."""
    out = []
    for r in REGLAS:
        for m in r["rx"].finditer(x or ""):
            s = m.group(0)
            if r["valida"] and not _valida(r["valida"], s):
                continue
            cmp = (
                re.sub(r"\D", "", unicodedata.normalize("NFKC", s))
                if r["tipo"] == "telefono"
                else s
            )
            if any(t == r["tipo"] and e.search(cmp) for t, e in EXCLUIR):
                continue
            if r["contexto"]:
                vent = x[max(0, m.start() - 150) : m.end() + 150]
                if not any(
                    CONTEXTO[g].search(vent) for g in r["contexto"].split("+")
                ):
                    continue
            out.append((r["id"], r["tipo"], m.start(), m.end()))
    return out


def retirar(x):
    h = sorted(hallazgos(x), key=lambda t: (t[2], -t[3]))
    if not h:
        return x
    tr = []
    for _, _, a, b in h:
        if tr and a <= tr[-1][1]:
            tr[-1][1] = max(tr[-1][1], b)
        else:
            tr.append([a, b])
    res, pos = "", 0
    for a, b in tr:
        res += x[pos:a] + MARCA
        pos = b
    return res + x[pos:]
