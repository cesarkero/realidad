# Segundo paso del formato de Python (2026-11-25, asistente:claude; tanda de
# formato de los .py, notas/plan_repositorio.md): lo que «ruff format» deja
# en más de 80 columnas.
#
#   python3 -I procesos/90_mantener/formato_py_partir.py entrada.py > salida.py
#
# - Comentarios: junta los párrafos partidos y los vuelve a partir a 80 (solo
#   si así ocupan menos líneas o alguna pasa de 80); un comentario largo al
#   final de una línea sube encima, con su sangría.
# - Docstrings: reparte por palabras los párrafos con alguna línea larga
#   (los puntos de lista, cada uno con su sangría).
# - Cadenas de una línea: en trozos seguidos ("a " "b"), que Python junta al
#   leer: el árbol sintáctico no cambia. Se cortan en espacios, fuera de las
#   llaves de una f-string; si no están entre paréntesis, se añaden.
# - «import a, b, c…» largo: en varios «import» seguidos.
# - SQL en cadenas de triple comilla: corta antes de AND, OR, WHERE, FROM,
#   JOIN, GROUP BY, ORDER BY…, fuera de los '…' de SQL y de las llaves.
# - Otras cadenas de triple comilla en la columna 0 (prompts, HTML): «\» al
#   final de la línea, que la une con la siguiente sin añadir nada (la
#   cadena queda idéntica).
# Con --comentarios, solo lo primero (antes de «ruff format», para que un
# comentario del final suba antes de que ruff parta la línea). Después hay que
# pasar «ruff format» y comprobar con formato_py_comprobar.py (en el SQL solo
# cambian saltos de línea y sangría; en los docstrings, los espacios).
import ast
import io
import re
import sys
import textwrap
import tokenize

ANCHO = 80
# punto de lista («- », «1. », «a) », «(b) ») o etiqueta alineada con dos
# espacios («Uso:  …»): el párrafo sigue con esa sangría colgante
MARCA = re.compile(
    r"^((-|\*|[0-9]+\.|\(?[0-9a-z]\))\s+|[A-Za-zÁÉÍÓÚáéíóúñ]"
    r"{2,12}:\s{2,})"
)
INICIO = re.compile(r"^([0-9]{4}-[0-9]{2}-[0-9]{2}(:| \()|Uso\b)")
# SQL: una orden o un trozo de WHERE («NOT EXISTS …», «p.estado = …»)
SQL = re.compile(
    r"^\s*(SELECT|WITH|INSERT|UPDATE|DELETE|CREATE|PRAGMA|NOT EXISTS)\b"
    r"|^\s*[a-z]\.[a-z_]+ (=|<>|(IN|IS|NOT|LIKE)\b)",
    re.I,
)
CORTE_SQL = re.compile(
    r" (?=(AND|OR|WHERE|FROM|LEFT JOIN|JOIN|GROUP BY|"
    r"ORDER BY|HAVING|LIMIT|UNION|ON|SET|VALUES|CASE|WHEN|"
    r"ELSE|END)\b)"
)
COMA_SQL = re.compile(r"(?<=,) (?=\S)")


def toks(src):
    return list(tokenize.generate_tokens(io.StringIO(src).readline))


# --- comentarios -----------------------------------------------------------


def comentarios(src):
    lineas = src.split("\n")
    solo = set()  # líneas con solo un comentario
    final = {}  # línea -> columna de un comentario al final de código
    codigo = set()
    for t in toks(src):
        if t.type == tokenize.COMMENT:
            if t.start[0] in codigo:
                final[t.start[0]] = t.start[1]
            else:
                solo.add(t.start[0])
        elif t.type not in (
            tokenize.NL,
            tokenize.NEWLINE,
            tokenize.INDENT,
            tokenize.DEDENT,
            tokenize.ENDMARKER,
        ):
            for n in range(t.start[0], t.end[0] + 1):
                codigo.add(n)
    sal = []
    par = []

    def trozo(l):
        m = re.match(r"^(\s*# )( *)(\S.*)$", l)
        return m and (m.group(1), len(m.group(2)), m.group(3))

    def cerrar():
        nonlocal par
        if par:
            sal.extend(rehacer(par))
        par = []

    def rehacer(p):
        t = [trozo(l) for l in p]
        if t[0][2].startswith("Uso"):
            return p
        base = t[0][0]
        m = MARCA.match(t[0][2])
        colgar = " " * len(m.group(1)) if m else ""
        texto = " ".join(x[2] for x in t)
        r = textwrap.wrap(
            texto,
            ANCHO - len(base),
            subsequent_indent=colgar,
            break_long_words=False,
            break_on_hyphens=False,
        )
        if len(r) < len(p) or any(len(l) > ANCHO for l in p):
            return [base + x for x in r]
        return p

    colgar = 0
    for i, l in enumerate(lineas, 1):
        # separador («# ------ título»): se acortan los guiones
        m = re.match(r"^(\s*# ?)([-=]{4,})(.*)$", l)
        if i in solo and m and len(l) > ANCHO:
            raya = m.group(2)[: max(4, len(m.group(2)) - (len(l) - ANCHO))]
            l = m.group(1) + raya + m.group(3)
            if len(l) <= ANCHO:
                cerrar()
                sal.append(l)
                continue
        t = trozo(l) if i in solo else None
        sigue = bool(t and par and t[0] == trozo(par[0])[0])
        if sigue:
            nueva = t[1] == 0 and (MARCA.match(t[2]) or INICIO.match(t[2]))
            sigue = not nueva and t[1] == colgar
        if not sigue:
            cerrar()
        if t is None:
            if i in final and len(l) > ANCHO:
                c = final[i]
                cod = l[:c].rstrip()
                nota = l[c:].lstrip("#").strip()
                sangria = re.match(r"\s*", l).group(0)
                sal.extend(
                    textwrap.wrap(
                        nota,
                        ANCHO - len(sangria) - 2,
                        initial_indent=sangria + "# ",
                        subsequent_indent=sangria + "# ",
                        break_long_words=False,
                        break_on_hyphens=False,
                    )
                )
                sal.append(cod)
            else:
                sal.append(l)
        elif sigue:
            par.append(l)
        elif t[1] > 0:
            # suelta, con sangría propia: si es larga, se parte con ella
            pre = t[0] + " " * t[1]
            if len(l) > ANCHO:
                sal.extend(
                    textwrap.wrap(
                        t[2],
                        ANCHO - len(pre),
                        initial_indent=pre,
                        subsequent_indent=pre,
                        break_long_words=False,
                        break_on_hyphens=False,
                    )
                )
            else:
                sal.append(l)
        else:
            par = [l]
            m = MARCA.match(t[2])
            colgar = len(m.group(1)) if m else 0
    cerrar()
    return "\n".join(sal)


# --- docstrings ------------------------------------------------------------


def docstrings(src):
    arbol = ast.parse(src)
    lineas = src.split("\n")
    cambios = []
    for n in ast.walk(arbol):
        cuerpo = getattr(n, "body", None)
        if not (
            isinstance(cuerpo, list)
            and cuerpo
            and isinstance(cuerpo[0], ast.Expr)
            and isinstance(cuerpo[0].value, ast.Constant)
            and isinstance(cuerpo[0].value.value, str)
        ):
            continue
        e = cuerpo[0]
        a, b = e.lineno, e.end_lineno
        if not any(len(lineas[k - 1]) > ANCHO for k in range(a, b + 1)):
            continue
        cambios.append((a, b, e.col_offset))
    for a, b, col in sorted(cambios, reverse=True):
        trozo = lineas[a - 1 : b]
        sangria = " " * col
        if not trozo[0][:col].isspace() and col:
            continue
        nuevo = rehacer_doc(
            [x[col:] if x[:col].isspace() else x.lstrip() for x in trozo],
            sangria,
        )
        lineas[a - 1 : b] = nuevo
    return "\n".join(lineas)


def rehacer_doc(trozo, sangria):
    # párrafos separados por líneas vacías; en cada uno, los puntos de
    # lista empiezan elemento
    sal = []
    par = []

    def cerrar():
        if not par:
            return
        if all(len(sangria) + len(x) <= ANCHO for x in par):
            sal.extend(sangria + x if x else "" for x in par)
        else:
            elementos = []  # [texto, sangría colgante, sangría extra]
            for x in par:
                y = x.strip()
                extra = len(x) - len(x.lstrip())
                m = MARCA.match(y)
                # sigue el elemento anterior si no es un punto nuevo y
                # tiene su sangría (la colgante, si es un punto de lista)
                sigue = (
                    elementos
                    and not m
                    and extra == elementos[-1][2] + elementos[-1][1]
                )
                if sigue:
                    elementos[-1][0] += " " + y
                else:
                    elementos.append([y, len(m.group(1)) if m else 0, extra])
            for texto, colgar, extra in elementos:
                pre = sangria + " " * extra
                sal.extend(
                    textwrap.wrap(
                        texto,
                        ANCHO - len(pre),
                        initial_indent=pre,
                        subsequent_indent=pre + " " * colgar,
                        break_long_words=False,
                        break_on_hyphens=False,
                    )
                )
        par.clear()

    for x in trozo:
        if not x.strip():
            cerrar()
            sal.append("")
        else:
            par.append(x)
    cerrar()
    return sal


# --- cadenas ---------------------------------------------------------------


def huecos(cuerpo, es_f, crudo=False):
    """Posiciones de los espacios del cuerpo de una cadena donde se puede
    cortar (fuera de llaves en una f-string, sin barra invertida delante);
    también tras una coma y, en una cadena cruda (expresiones regulares),
    tras «|»."""
    pos = []
    prof = 0
    i = 0
    while i < len(cuerpo):
        c = cuerpo[i]
        if c == "\\":
            i += 2
            continue
        if es_f and c in "{}":
            if prof == 0 and cuerpo[i : i + 2] in ("{{", "}}"):
                i += 2
                continue
            prof += 1 if c == "{" else -1
        elif (c in " ,|") and prof == 0 and 0 < i < len(cuerpo) - 1:
            pos.append(i)
        i += 1
    return pos


def partir_cadena(texto, ancho, primero):
    m = re.match(r"^([rRbBuUfF]{0,2})('''|\"\"\"|'|\")", texto)
    pre, q = m.group(1), m.group(2)
    if len(q) == 3:
        return None
    cuerpo = texto[len(pre) + 1 : -1]
    es_f = "f" in pre.lower()
    trozos = []
    ini = 0
    ult = None
    crudo = "r" in pre.lower()
    for p in huecos(cuerpo, es_f, crudo) + [len(cuerpo)]:
        if (
            p - ini + 1 > (primero if not trozos else ancho)
            and ult is not None
            and ult > ini
        ):
            trozos.append(cuerpo[ini : ult + 1])
            ini = ult + 1
        ult = p
    trozos.append(cuerpo[ini:])
    if len(trozos) < 2:
        return None
    sin_f = pre.replace("f", "").replace("F", "")
    return [
        (pre if "{" in t or "}" in t else sin_f) + q + t + q for t in trozos
    ]


def cadenas(src):
    lineas = src.split("\n")
    ts = toks(src)
    # profundidad de paréntesis antes de cada token
    prof = 0
    docs = set()
    for n in ast.walk(ast.parse(src)):
        cuerpo = getattr(n, "body", None)
        if (
            isinstance(cuerpo, list)
            and cuerpo
            and isinstance(cuerpo[0], ast.Expr)
            and isinstance(cuerpo[0].value, ast.Constant)
        ):
            docs.add(cuerpo[0].lineno)
    candidatos = []  # (línea, col_ini, col_fin, entre_paréntesis)
    i = 0
    fst = getattr(tokenize, "FSTRING_START", None)
    while i < len(ts):
        t = ts[i]
        if t.type == tokenize.OP and t.string in "([{":
            prof += 1
        elif t.type == tokenize.OP and t.string in ")]}":
            prof -= 1
        ini = fin = None
        if t.type == tokenize.STRING and t.start[0] == t.end[0]:
            ini, fin = t.start, t.end
        elif fst is not None and t.type == fst:
            nivel = 0
            j = i
            while j < len(ts):
                if ts[j].type == fst:
                    nivel += 1
                elif ts[j].type == tokenize.FSTRING_END:
                    nivel -= 1
                    if nivel == 0:
                        break
                j += 1
            if ts[j].end[0] == t.start[0]:
                ini, fin = t.start, ts[j].end
            i = j
        if (
            ini
            and len(lineas[ini[0] - 1]) > ANCHO
            and ini[0] not in docs
            and fin[1] - ini[1] > 20
        ):
            vecino = (
                ts[i + 1].type == tokenize.STRING
                or (fst is not None and ts[i + 1].type == fst)
                or ts[i - 1].type == tokenize.STRING
            )
            candidatos.append((ini[0], ini[1], fin[1], prof > 0, vecino))
        i += 1
    # la cadena más larga de cada línea
    mejor = {}
    for c in candidatos:
        if c[0] not in mejor or c[2] - c[1] > mejor[c[0]][2] - mejor[c[0]][1]:
            mejor[c[0]] = c
    for n, ini, fin, dentro, vecino in sorted(mejor.values(), reverse=True):
        if not dentro and vecino:
            continue
        l = lineas[n - 1]
        sangria = len(l) - len(l.lstrip()) + 4
        texto = l[ini:fin]
        q = 2 + len(re.match(r"^[rRbBuUfF]*", texto).group(0))
        ancho = ANCHO - sangria - q - 3
        trozos = partir_cadena(texto, ancho, max(ANCHO - ini - q - 3, 20))
        if not trozos:
            continue
        unido = ("\n" + " " * sangria).join(trozos)
        if not dentro:
            unido = "(" + unido + ")"
        lineas[n - 1] = l[:ini] + unido + l[fin:]
    return "\n".join(lineas)


def imports(src):
    """«import a, b, c…» de más de 80: en varios «import» seguidos."""
    sal = []
    for l in src.split("\n"):
        m = re.match(r"^(\s*)import ([\w., ]+)$", l)
        if not m or len(l) <= ANCHO:
            sal.append(l)
            continue
        pre = m.group(1) + "import "
        nombres = [x.strip() for x in m.group(2).split(",")]
        actual = []
        for x in nombres:
            if actual and len(pre + ", ".join(actual + [x])) > ANCHO:
                sal.append(pre + ", ".join(actual))
                actual = []
            actual.append(x)
        sal.append(pre + ", ".join(actual))
    return "\n".join(sal)


def continuar(src):
    """Líneas largas de cadenas de triple comilla (no crudas) que empiezan
    en la columna 0 (prompts, HTML): se cortan en un espacio con «\\» al
    final, que une la línea con la siguiente sin añadir nada (la cadena no
    cambia). La continuación va también en la columna 0."""
    lineas = src.split("\n")
    fst = getattr(tokenize, "FSTRING_START", None)
    ts = toks(src)
    docs = set()
    for n in ast.walk(ast.parse(src)):
        cuerpo = getattr(n, "body", None)
        if (
            isinstance(cuerpo, list)
            and cuerpo
            and isinstance(cuerpo[0], ast.Expr)
            and isinstance(cuerpo[0].value, ast.Constant)
        ):
            docs.add(cuerpo[0].lineno)
    rangos = []  # (línea inicial, línea final, es f-string)
    i = 0
    while i < len(ts):
        t = ts[i]
        ini = fin = None
        if t.type == tokenize.STRING:
            ini, fin, txt, es_f = t.start, t.end, t.string, False
        elif fst is not None and t.type == fst:
            nivel = 0
            j = i
            while j < len(ts):
                if ts[j].type == fst:
                    nivel += 1
                elif ts[j].type == tokenize.FSTRING_END:
                    nivel -= 1
                    if nivel == 0:
                        break
                j += 1
            ini, fin, txt, es_f = t.start, ts[j].end, t.string, True
            i = j
        if ini:
            pre = re.match(r"^[rRbBuUfF]*", txt).group(0)
            triple = txt[len(pre) : len(pre) + 3] in ('"""', "'''")
            if triple and "r" not in pre.lower() and ini[0] not in docs:
                rangos.append((ini[0], fin[0], es_f))
        i += 1
    for a, b, es_f in reversed(rangos):
        for n in range(b, a - 1, -1):
            l = lineas[n - 1]
            if len(l) <= ANCHO:
                continue
            if n == a:
                sig = lineas[n] if n < b else ""
                if b > a and sig[:1] in (" ", "\t"):
                    continue
                # en la primera línea, después de las comillas de apertura
                m = re.search(r"[rRbBuUfF]*(\"\"\"|'''')", l)
                desde = m.end() if m else 0
            else:
                if l[:1] in (" ", "\t"):
                    continue
                desde = 0
            partes = []
            resto = l
            while len(resto) > ANCHO:
                cortes = [
                    p
                    for p in huecos_linea(resto, es_f, desde)
                    if p <= ANCHO - 2
                ]
                if not cortes:
                    break
                p = max(cortes)
                partes.append(resto[: p + 1] + "\\")
                resto = resto[p + 1 :]
                desde = 0
            partes.append(resto)
            lineas[n - 1 : n] = partes
    return "\n".join(lineas)


def huecos_linea(l, es_f, desde):
    """Espacios de una línea de cadena donde cortar: tras «desde», fuera de
    llaves (f-string), sin barra invertida delante ni espacio detrás."""
    pos = []
    prof = 0
    i = 0
    while i < len(l):
        c = l[i]
        if c == "\\":
            i += 2
            continue
        if es_f and c in "{}":
            if prof == 0 and l[i : i + 2] in ("{{", "}}"):
                i += 2
                continue
            prof += 1 if c == "{" else -1
        elif (
            c == " "
            and prof == 0
            and i > desde + 10
            and i + 1 < len(l)
            and l[i + 1] != " "
        ):
            pos.append(i)
        i += 1
    return pos


def sql(src):
    """Corta las líneas largas de las cadenas de SQL de varias líneas."""
    lineas = src.split("\n")
    fst = getattr(tokenize, "FSTRING_START", None)
    ts = toks(src)
    rangos = []
    i = 0
    while i < len(ts):
        t = ts[i]
        if t.type == tokenize.STRING and t.string.endswith(('"""', "'''")):
            cuerpo = re.sub(r"^[rRbBuUfF]*('''|\"\"\")", "", t.string)
            if SQL.match(cuerpo):
                rangos.append((t.start, t.end))
        elif fst is not None and t.type == fst:
            nivel = 0
            j = i
            while j < len(ts):
                if ts[j].type == fst:
                    nivel += 1
                elif ts[j].type == tokenize.FSTRING_END:
                    nivel -= 1
                    if nivel == 0:
                        break
                j += 1
            if t.string.endswith(('"""', "'''")):
                medio = "".join(
                    x.string
                    for x in ts[i + 1 : j]
                    if x.type == tokenize.FSTRING_MIDDLE
                )
                if SQL.match(medio):
                    rangos.append((t.start, ts[j].end))
            i = j
        i += 1
    for (a, ca), (b, cb) in reversed(rangos):
        es_f = True
        for n in range(b, a - 1, -1):
            l = lineas[n - 1]
            if len(l) <= ANCHO:
                continue
            desde = ca + 4 if n == a else 0
            # la sangría de la línea; en la primera, la de la siguiente
            # (la que eligió quien la escribió) o la de la cadena + 4
            sig = lineas[n] if n < b else ""
            if n == a:
                sangria = len(sig) - len(sig.lstrip()) if sig.strip() else 0
                sangria = sangria if sangria > ca else ca + 4
            else:
                sangria = len(l) - len(l.lstrip())
                # sangría muy honda: a la de la cadena + 4
                if sangria > ca + 4:
                    l = " " * (ca + 4) + l.lstrip()
                    sangria = ca + 4
            if n != a and sangria < 4:
                sangria = 4
            partes = []
            resto = l
            pre = ""
            while len(pre + resto) > ANCHO:
                linea = pre + resto
                minimo = max(desde, len(linea) - len(linea.lstrip())) + 10
                cortes = []
                # antes de una palabra clave y, si no hay, tras una coma
                for patron in (CORTE_SQL, COMA_SQL):
                    cortes = [
                        m.start()
                        for m in patron.finditer(linea)
                        # no en la sangría ni muy al principio
                        if minimo < m.start() <= ANCHO
                        and fuera_de_literal(linea, m.start(), es_f)
                    ]
                    if cortes:
                        break
                if not cortes:
                    break
                planos = [c for c in cortes if parentesis(linea, c) == 0]
                p = max(planos or cortes)
                partes.append(linea[:p])
                resto = linea[p + 1 :]
                pre = " " * sangria
                desde = 0
            partes.append(pre + resto)
            lineas[n - 1 : n] = partes
    return "\n".join(lineas)


def parentesis(linea, p):
    """Paréntesis abiertos entre el principio de la línea y p."""
    return max(0, linea[:p].count("(") - linea[:p].count(")"))


def fuera_de_literal(linea, p, es_f):
    """¿La posición p está fuera de un '…' de SQL y de las llaves?"""
    comilla = False
    prof = 0
    for c in linea[:p]:
        if c == "'" and prof == 0:
            comilla = not comilla
        elif es_f and c == "{":
            prof += 1
        elif es_f and c == "}":
            prof -= 1
    return not comilla and prof == 0


if __name__ == "__main__":
    if len(sys.argv) not in (2, 3):
        sys.exit("uso: formato_py_partir.py [--comentarios] <entrada.py>")
    pasos = (comentarios, docstrings, imports, cadenas, sql, continuar)
    if "--comentarios" in sys.argv:
        sys.argv.remove("--comentarios")
        pasos = (comentarios,)
    with open(sys.argv[1], encoding="utf-8") as f:
        src = f.read()
    for paso in pasos:
        try:
            nuevo = paso(src)
            ast.parse(nuevo)
            src = nuevo
        except SyntaxError as e:
            print(
                f"aviso: {paso.__name__} dejado sin aplicar ({e})",
                file=sys.stderr,
            )
    sys.stdout.write(src)
