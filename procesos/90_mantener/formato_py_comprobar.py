# Comprueba que un cambio de formato en un script de Python no cambia el
# código (2026-11-25; el equivalente de formato_sh_comprobar.sh).
#
#   python3 -I procesos/90_mantener/formato_py_comprobar.py antes.py despues.py
#
# Compara el árbol sintáctico (ast.dump) de los dos archivos: si coincide, solo
# ha cambiado el aspecto (sangría, líneas partidas, comentarios, cadenas
# partidas en trozos seguidos, que Python junta al leer). En los docstrings no
# cuentan los espacios ni los saltos de línea (se pueden volver a partir); en
# las cadenas de SQL, los saltos de línea y la sangría que los sigue (un espacio
# suelto sí cuenta); dos «import» seguidos cuentan como uno. Además lista las
# líneas de más de 80 caracteres. Sale con 0 si es igual y 1 si no.
import ast
import re
import sys


# SQL: una orden o un trozo de WHERE («NOT EXISTS …», «p.estado = …»)
SQL = re.compile(
    r"^\s*(SELECT|WITH|INSERT|UPDATE|DELETE|CREATE|PRAGMA|NOT EXISTS)\b"
    r"|^\s*[a-z]\.[a-z_]+ (=|<>|(IN|IS|NOT|LIKE)\b)",
    re.I,
)


def sin_saltos(s):
    return re.sub(r"[ \t]*\n\s*", " ", s)


def arbol(ruta):
    with open(ruta, encoding="utf-8") as f:
        t = ast.parse(f.read())
    for n in ast.walk(t):
        # SQL: no cuentan los saltos de línea ni la sangría que los sigue
        if (
            isinstance(n, ast.Constant)
            and isinstance(n.value, str)
            and SQL.match(n.value)
        ):
            n.value = sin_saltos(n.value)
        elif (
            isinstance(n, ast.JoinedStr)
            and n.values
            and isinstance(n.values[0], ast.Constant)
            and SQL.match(n.values[0].value)
        ):
            for v in n.values:
                if isinstance(v, ast.Constant):
                    v.value = sin_saltos(v.value)
        cuerpo = getattr(n, "body", None)
        if (
            isinstance(cuerpo, list)
            and cuerpo
            and isinstance(cuerpo[0], ast.Expr)
            and isinstance(cuerpo[0].value, ast.Constant)
            and isinstance(cuerpo[0].value.value, str)
        ):
            cuerpo[0].value.value = " ".join(cuerpo[0].value.value.split())
    # «import a, b» partido en dos «import» seguidos: igual
    for n in ast.walk(t):
        cuerpo = getattr(n, "body", None)
        if not isinstance(cuerpo, list):
            continue
        junto = []
        for x in cuerpo:
            if (
                isinstance(x, ast.Import)
                and junto
                and isinstance(junto[-1], ast.Import)
            ):
                junto[-1].names += x.names
            else:
                junto.append(x)
        n.body = junto
    return ast.dump(t)


if len(sys.argv) != 3:
    sys.exit("uso: formato_py_comprobar.py <antes.py> <despues.py>")
antes, despues = sys.argv[1:]
try:
    igual = arbol(antes) == arbol(despues)
except SyntaxError as e:
    print(f"ERROR: no se puede leer: {e}")
    sys.exit(1)
if not igual:
    print(f"DISTINTO: {despues} (cambia el código, no solo el aspecto)")
    sys.exit(1)
print(f"igual: {despues}")
with open(despues, encoding="utf-8") as f:
    largas = [
        f"{i} ({len(l)})"
        for i, l in enumerate(f.read().split("\n"), 1)
        if len(l) > 80
    ]
if largas:
    print("  líneas de más de 80 (línea y longitud):", " ".join(largas))
