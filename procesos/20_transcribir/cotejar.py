"""Cotejo palabra a palabra entre una transcripción oficial y una de Whisper.

Uso:  .venv/bin/python -I procesos/20_transcribir/cotejar.py OFICIAL.json
      AUTO.json SALIDA.json

OFICIAL.json: {"turnos": [{"hablante": ..., "texto": ...}, ...]}
AUTO.json:    salida de transcribir.py (segmentos con palabras y segundos)

Normaliza las dos (minúsculas, sin tildes ni signos, cifras sin puntos de
millar), las alinea con difflib y cuenta palabras iguales, sustituidas, solo
en la oficial y solo en el audio. Lo que queda antes del primer tramo común y
después del último (cortinillas, el vídeo que empieza tarde) no se cuenta.

Cada desacuerdo se clasifica con reglas fijas:
muletilla   solo palabras de relleno («eh», «bueno», «o sea»…)
repeticion  la misma palabra o palabras dichas dos veces seguidas
numero      cifras escritas de otra forma («2.700» / «dos mil setecientas»)
contenido   todo lo demás
Es trabajo técnico y reproducible: no usa modelos de lenguaje.
"""

import json, re, sys, unicodedata
from difflib import SequenceMatcher

RELLENO = {
    "eh",
    "ehm",
    "em",
    "emm",
    "mm",
    "mmm",
    "ah",
    "uh",
    "bueno",
    "pues",
    "vale",
    "digamos",
    "vamos",
    "claro",
    "entonces",
    "este",
    "osea",
}
NUMEROS = {
    "cero",
    "uno",
    "una",
    "dos",
    "tres",
    "cuatro",
    "cinco",
    "seis",
    "siete",
    "ocho",
    "nueve",
    "diez",
    "once",
    "doce",
    "trece",
    "catorce",
    "quince",
    "veinte",
    "treinta",
    "cuarenta",
    "cincuenta",
    "sesenta",
    "setenta",
    "ochenta",
    "noventa",
    "cien",
    "ciento",
    "cientos",
    "mil",
    "millon",
    "millones",
    "por",
    "ciento",
    "coma",
    "y",
}
# palabras seguidas iguales para dar por empezado el tramo común
MINIMO_COMUN = 5
# desacuerdos de al menos tantas palabras se listan uno a uno
TRAMO_LISTADO = 6


def normal(palabra):
    p = unicodedata.normalize("NFD", palabra.lower())
    p = "".join(c for c in p if unicodedata.category(c) != "Mn")
    p = re.sub(r"(?<=\d)[.,](?=\d)", "", p)
    return re.sub(r"[^\w]", "", p)


def fichas(texto):
    texto = texto.replace("%", " por ciento ")
    return [(normal(w), w) for w in texto.split() if normal(w)]


def main():
    ruta_of, ruta_au, salida = sys.argv[1:4]
    of = json.load(open(ruta_of, encoding="utf-8"))
    au = json.load(open(ruta_au, encoding="utf-8"))

    A, A_raw, A_turno = [], [], []
    turnos = of["turnos"]
    for k, t in enumerate(turnos):
        for n, r in fichas(t["texto"]):
            A.append(n)
            A_raw.append(r)
            A_turno.append(k)
    B, B_raw, B_t = [], [], []
    for s in au["segmentos"]:
        for w in s.get("palabras") or []:
            for n, r in fichas(w["palabra"]):
                B.append(n)
                B_raw.append(r)
                B_t.append(w["inicio"])

    def periodista(k):
        h = turnos[k].get("hablante") or ""
        # «Belén Carreño (El País)»: los periodistas llevan su medio
        return "(" in h

    def es_relleno(xs):
        j = " ".join(xs).replace("o sea", "osea").split()
        return len(j) > 0 and all(x in RELLENO for x in j)

    def es_repeticion(xs, seq, ini, fin):
        n = len(xs)
        return n > 0 and (
            seq[max(0, ini - n) : ini] == xs or seq[fin : fin + n] == xs
        )

    def es_numero(xs, ys):
        todo = xs + ys
        return any(any(c.isdigit() for c in x) for x in todo) and all(
            any(c.isdigit() for c in x) or x in NUMEROS for x in todo
        )

    ops = SequenceMatcher(None, A, B, autojunk=False).get_opcodes()
    comunes = [
        i
        for i, o in enumerate(ops)
        if o[0] == "equal" and o[2] - o[1] >= MINIMO_COMUN
    ]
    if not comunes:
        sys.exit("Sin tramo común: ¿es el mismo acto?")
    nucleo = ops[comunes[0] : comunes[-1] + 1]
    fuera_of = ops[comunes[0]][1] + (len(A) - ops[comunes[-1]][2])
    fuera_au = ops[comunes[0]][3] + (len(B) - ops[comunes[-1]][4])

    tipos = {
        "gobierno": dict(
            palabras=0, iguales=0, sustituidas=0, solo_oficial=0, solo_audio=0
        ),
        "periodista": dict(
            palabras=0, iguales=0, sustituidas=0, solo_oficial=0, solo_audio=0
        ),
    }
    cat = {
        lado: {"muletilla": 0, "repeticion": 0, "numero": 0, "contenido": 0}
        for lado in ("sustituidas", "solo_oficial", "solo_audio")
    }
    tot = dict(iguales=0, sustituidas=0, solo_oficial=0, solo_audio=0)
    tramos = []
    for op, i1, i2, j1, j2 in nucleo:
        k = A_turno[min(i1, len(A) - 1)]
        tp = tipos["periodista" if periodista(k) else "gobierno"]
        for i in range(i1, i2):
            tipos["periodista" if periodista(A_turno[i]) else "gobierno"][
                "palabras"
            ] += 1
        la, lb = i2 - i1, j2 - j1
        if op == "equal":
            tot["iguales"] += la
            for i in range(i1, i2):
                tipos["periodista" if periodista(A_turno[i]) else "gobierno"][
                    "iguales"
                ] += 1
            continue
        xs, ys = A[i1:i2], B[j1:j2]
        sub = min(la, lb)
        so, sa = la - sub, lb - sub
        tot["sustituidas"] += sub
        tot["solo_oficial"] += so
        tot["solo_audio"] += sa
        tp["sustituidas"] += sub
        tp["solo_oficial"] += so
        tp["solo_audio"] += sa
        if es_numero(xs, ys):
            c = "numero"
        elif sa and not la and es_relleno(ys):
            c = "muletilla"
        elif so and not lb and es_relleno(xs):
            c = "muletilla"
        elif sa and not la and es_repeticion(ys, B, j1, j2):
            c = "repeticion"
        elif so and not lb and es_repeticion(xs, A, i1, i2):
            c = "repeticion"
        elif sa and la and es_relleno(ys[sub:]) and xs == ys[:sub]:
            c = "muletilla"
        else:
            c = "contenido"
        if sub:
            cat["sustituidas"][c] += sub
        if so:
            cat["solo_oficial"][c] += so
        if sa:
            cat["solo_audio"][c] += sa
        if max(so, sa) >= TRAMO_LISTADO and c == "contenido":
            tramos.append(
                {
                    "lado": "solo_oficial" if so > sa else "solo_audio",
                    "palabras": max(so, sa),
                    "segundo": round(B_t[min(j1, len(B) - 1)], 1),
                    "hablante": turnos[k].get("hablante"),
                    "periodista": periodista(k),
                    "oficial": " ".join(A_raw[i1:i2]),
                    "audio": " ".join(B_raw[j1:j2]),
                    "antes": " ".join(A_raw[max(0, i1 - 8) : i1]),
                    "despues": " ".join(A_raw[i2 : i2 + 8]),
                }
            )

    # palabras de la oficial dentro del tramo común
    n = sum(tot.values()) - tot["solo_audio"]
    total = dict(
        palabras_oficial=n,
        palabras_auto=tot["iguales"] + tot["sustituidas"] + tot["solo_audio"],
        **tot,
        fuera_oficial=fuera_of,
        fuera_audio=fuera_au,
        duracion_s=au.get("duracion_s"),
        modelo=au.get("modelo"),
    )
    tramos.sort(key=lambda t: -t["palabras"])
    json.dump(
        {
            "total": total,
            "por_tipo": tipos,
            "categorias": cat,
            "tramos": tramos,
        },
        open(salida, "w", encoding="utf-8"),
        ensure_ascii=False,
    )


if __name__ == "__main__":
    main()
