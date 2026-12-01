#!/usr/bin/env python3
"""Ocultación cautelar de perfiles de SOCIAL-LAB con seudónimo (particulares)
tras una petición de retirada (P0). Código: asistente:claude. «botlab», en
rutas y funciones, es el nombre interno de SOCIAL-LAB.

Es la ÚNICA acción automática que un correo puede provocar en la web. Límites
fijos:
- solo un perfil seudonimizado existente (Perfil-XXXXXX con publica = 0 y sin
  excluir en data/botlab/seudonimos.tsv);
nunca una cuenta pública ni una persona pública, ni nada que no sea una ficha de
SOCIAL-LAB;
- como mucho un perfil por correo (si el correo apunta a dos distintos, o el
  enlace y el código no casan, ninguno);
- como mucho TOPE_DIA ocultaciones automáticas al día (cuentan también las ya
  restauradas);
- solo si el correo pasa DMARC o DKIM alineado con el remitente (lo comprueba
  procesos/80_atender/correo_recoger.py);
- dura hasta que el usuario decide en el panel (peticiones.py): «Restaurar» o
  «Mantener oculto».

Registro: $REALIDAD_PRIVADO/PETICIONES/ocultos_cautelar.jsonl (privado, 600;
solo se añade; vale la última línea de cada código): {"codigo", "red", "fecha",
"peticion", "estado": "oculto" | "mantenido" | "restaurado", "por"}

Mecanismo (sin tocar R/botlab.R ni la exportación): web/datos/botlab sigue
completo y lo que se PUBLICA se filtra. `--aplicar <dir>` quita los perfiles
ocultos de <dir>: fila del buscador (indice.json, y videos_cuentas.json, que
guarda posiciones de esas filas), puntuaciones (puntos.json), la ficha de su
bloque (bloques/NNNN.json; el bloque es el hash Jenkins del seudónimo, el mismo
que digest2int de R y bloque_de de web/social-lab.qmd) y sus ejemplos y su
nombre en menciones/. Lo llama procesos/40_publicar/publicar_minipc.sh sobre
web/_site/datos/botlab antes de cada subida (si falla, no se sube), así que
ninguna exportación nueva lo devuelve. Al restaurar no hay que hacer nada más:
en la siguiente publicación horaria el rsync de web/datos vuelve a copiar los
archivos completos (tamaño distinto) y el filtro ya no lo quita.

«Mantener oculto» = retirada completa: además, la cuenta
pasa a $REALIDAD_PRIVADO/botlab/retiradas.csv (red, cuenta_id, fecha,
motivo_publico), la lista que ya usan botlab_exportar_perfiles(),
x_exportar_perfiles() y procesos/30_analizar/botlab_menciones.py para omitirla
por completo (ficha, índice, «responde a», «le responden», «coincide con»,
menciones). Ese CSV lleva el id real de la cuenta en su red: es local
(.gitignore, fuera de web/; permisos 600) y no se publica. «Restaurar» después
de «Mantener oculto» quita esa fila (solo la que puso el panel, con
MOTIVO_RETIRADA).

Uso:  python3 -I procesos/80_atender/peticiones_ocultar.py --aplicar
      web/_site/datos/botlab
python3 -I procesos/80_atender/peticiones_ocultar.py --lista"""

import glob, json, os, re, sys, time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import peticiones_lib as lib  # noqa: E402

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
# claves y datos privados, fuera del repositorio
PRIV = os.environ.get(
    "REALIDAD_PRIVADO", os.path.expanduser("~/.realidad-privado")
)
DIR = os.path.join(PRIV, "PETICIONES")
OCULTOS = os.path.join(DIR, "ocultos_cautelar.jsonl")
SEUDONIMOS = os.path.join(RAIZ, "data", "botlab", "seudonimos.tsv")
TOPE_DIA = 5
# estados en los que la ficha no se publica
OCULTA = ("oculto", "mantenido")
REGLA = "regla:retirada-cautelar-v1"
RX_CODIGO = re.compile(r"\bPerfil-[A-Z0-9]{6}\b")
RETIRADAS = os.path.join(PRIV, "botlab", "retiradas.csv")
MOTIVO_RETIRADA = "retirada a petición de su titular"


def leer(ilegibles=None):
    """Último estado de cada código: {codigo: registro}. Las líneas
    ilegibles se añaden a la lista `ilegibles`, si se pasa."""
    return lib.ultimo(OCULTOS, "codigo", ilegibles)


def ocultos():
    return {c for c, d in leer().items() if d.get("estado") in OCULTA}


def anotar(codigo, red, peticion, estado, por):
    if not RX_CODIGO.fullmatch(codigo or "") or estado not in (
        "oculto",
        "mantenido",
        "restaurado",
    ):
        raise ValueError("código o estado no válido")
    os.makedirs(DIR, exist_ok=True)
    with open(OCULTOS, "a", encoding="utf-8") as f:
        f.write(
            json.dumps(
                {
                    "codigo": codigo,
                    "red": red,
                    "fecha": time.strftime("%Y-%m-%dT%H:%M:%S%z"),
                    "peticion": peticion,
                    "estado": estado,
                    "por": por,
                },
                ensure_ascii=False,
            )
            + "\n"
        )
    os.chmod(OCULTOS, 0o600)


def _seudonimos():
    """{codigo: (red, publica, excluida)} y {(red, clave en minúsculas):
    codigo} para id y usuario."""
    por_cod, por_cuenta = {}, {}
    if not os.path.exists(SEUDONIMOS):
        return por_cod, por_cuenta
    with open(SEUDONIMOS, encoding="utf-8") as f:
        cab = f.readline().rstrip("\n").split("\t")
        i = {
            k: cab.index(k)
            for k in (
                "red",
                "id_red",
                "usuario",
                "seudonimo",
                "publica",
                "excluida",
            )
        }
        for l in f:
            c = l.rstrip("\n").split("\t")
            if len(c) < len(cab):
                continue
            red, cod = c[i["red"]], c[i["seudonimo"]]
            por_cod[cod] = (
                red,
                c[i["publica"]] == "1",
                c[i["excluida"]] == "1",
            )
            for k in (c[i["id_red"]], c[i["usuario"]].lstrip("@")):
                if k:
                    por_cuenta[(red, k.lower())] = cod
    return por_cod, por_cuenta


def _cuenta_de(codigo):
    """(red, id de la cuenta en su red) de un seudónimo, desde
    data/botlab/seudonimos.tsv (privado)."""
    if not os.path.exists(SEUDONIMOS):
        return None, None
    with open(SEUDONIMOS, encoding="utf-8") as f:
        cab = f.readline().rstrip("\n").split("\t")
        i_red, i_id, i_seud = (
            cab.index("red"),
            cab.index("id_red"),
            cab.index("seudonimo"),
        )
        for l in f:
            c = l.rstrip("\n").split("\t")
            if len(c) > i_seud and c[i_seud] == codigo:
                return c[i_red], c[i_id]
    return None, None


def _filas_retiradas():
    import csv

    if not os.path.exists(RETIRADAS):
        return ["red,cuenta_id,fecha,motivo_publico\n"], []
    lineas = open(RETIRADAS, encoding="utf-8").read().splitlines(keepends=True)
    datos = [
        (i, next(csv.reader([l])))
        for i, l in enumerate(lineas)
        if i > 0 and l.strip() and not l.lstrip().startswith("#")
    ]
    return lineas, datos


def _escribir_retiradas(lineas):
    tmp = RETIRADAS + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        f.write("".join(l if l.endswith("\n") else l + "\n" for l in lineas))
    os.chmod(tmp, 0o600)
    os.replace(tmp, RETIRADAS)


def retirar(codigo):
    """«Mantener oculto»: añade la cuenta a
    $REALIDAD_PRIVADO/botlab/retiradas.csv (si no está). Devuelve True si la
    añadió."""
    red, cid = _cuenta_de(codigo)
    if not red or not cid or not re.fullmatch(r"[\w-]{1,64}", cid):
        return False
    lineas, datos = _filas_retiradas()
    if any(
        r[:2]
        and r[0].strip().lower() == red
        and r[1].strip().lower() == cid.lower()
        for _, r in datos
    ):
        return False
    _escribir_retiradas(
        lineas
        + [f"{red},{cid},{time.strftime('%Y-%m-%d')},{MOTIVO_RETIRADA}\n"]
    )
    return True


def desretirar(codigo):
    """Deshace retirar(): quita solo la fila que puso el panel (misma cuenta
    y MOTIVO_RETIRADA)."""
    red, cid = _cuenta_de(codigo)
    if not red or not cid:
        return False
    lineas, datos = _filas_retiradas()
    fuera = {
        i
        for i, r in datos
        if len(r) >= 4
        and r[0].strip().lower() == red
        and r[1].strip().lower() == cid.lower()
        and r[3].strip() == MOTIVO_RETIRADA
    }
    if fuera:
        _escribir_retiradas([l for i, l in enumerate(lineas) if i not in fuera])
    return bool(fuera)


def _de_enlace(texto, por_cuenta):
    """Seudónimos a los que apunta un enlace de cuenta (YouTube por id de
    canal o @usuario; X por usuario)."""
    out = set()
    for m in re.finditer(
        r"youtube\.com/channel/(UC[\w-]{22})", texto or "", re.I
    ):
        out.add(por_cuenta.get(("youtube", m.group(1).lower())))
    for m in re.finditer(r"youtube\.com/@([\w.\-]{3,30})", texto or "", re.I):
        out.add(por_cuenta.get(("youtube", m.group(1).lower())))
    for m in re.finditer(
        r"(?<![\w.])(?:x|twitter)\.com/@?(\w{1,15})\b", texto or "", re.I
    ):
        if m.group(1).lower() not in (
            "home",
            "i",
            "search",
            "intent",
            "share",
            "hashtag",
        ):
            out.add(por_cuenta.get(("x", m.group(1).lower())))
    return out


def evaluar(asunto, pagina, cuenta):
    """¿A qué perfil seudonimizado apunta la petición? Devuelve (codigo,
    red, motivo); codigo None si no se oculta nada."""
    por_cod, por_cuenta = _seudonimos()
    if not por_cod:
        return None, "", "sin tabla de seudónimos"
    citados = set(RX_CODIGO.findall(f"{asunto}\n{pagina}"))
    enlazados = _de_enlace(cuenta, por_cuenta)
    if None in enlazados and not citados:
        return (
            None,
            "",
            "el enlace no corresponde a ningún perfil de SOCIAL-LAB",
        )
    enlazados.discard(None)
    if citados and enlazados and citados != enlazados:
        return (
            None,
            "",
            "el enlace de la cuenta y el código del perfil no coinciden",
        )
    todos = citados | enlazados
    if not todos:
        return None, "", "no apunta a ningún perfil de SOCIAL-LAB"
    if len(todos) > 1:
        return (
            None,
            "",
            "apunta a varios perfiles (se oculta como mucho uno por correo)",
        )
    cod = todos.pop()
    if cod not in por_cod:
        return None, "", f"{cod} no es un perfil seudonimizado existente"
    red, publica, excluida = por_cod[cod]
    if publica:
        return (
            None,
            "",
            f"{cod} es una cuenta pública: nunca se oculta de forma automática",
        )
    if excluida:
        return None, "", f"{cod} ya está excluido de la web"
    return cod, red, ""


def ocultar(codigo, red, peticion):
    """Oculta de forma cautelar (con tope diario). Devuelve (hecho, motivo)."""
    reg = leer()
    if reg.get(codigo, {}).get("estado") in OCULTA:
        return False, "ya estaba oculto"
    if reg.get(codigo, {}).get("estado") == "restaurado":
        return False, "el usuario ya lo restauró: no se vuelve a ocultar solo"
    hoy = time.strftime("%Y-%m-%d")
    n_hoy = 0
    if os.path.exists(OCULTOS):
        for l in open(OCULTOS, encoding="utf-8"):
            try:
                d = json.loads(l)
            except ValueError:
                continue
            n_hoy += (
                d.get("estado") == "oculto"
                and d.get("por") == REGLA
                and d.get("fecha", "").startswith(hoy)
            )
    if n_hoy >= TOPE_DIA:
        return (
            False,
            f"tope diario alcanzado ({TOPE_DIA} ocultaciones automáticas)",
        )
    anotar(codigo, red, peticion, "oculto", REGLA)
    return True, ""


# --- filtro de lo publicado
# ------------------------------------------------------------------------------


def bloque_de(s, n):
    """Jenkins one-at-a-time de 32 bits (= digest::digest2int(s, 0L) de R)
    módulo n, como bloque_de en social-lab.qmd."""
    h = 0
    for c in s.encode("utf-8"):
        h = (h + c) & 0xFFFFFFFF
        h = (h + (h << 10)) & 0xFFFFFFFF
        h ^= h >> 6
    h = (h + (h << 3)) & 0xFFFFFFFF
    h ^= h >> 11
    h = (h + (h << 15)) & 0xFFFFFFFF
    return (h - (1 << 32) if h >= (1 << 31) else h) % n


def _cargar(ruta):
    with open(ruta, encoding="utf-8") as f:
        return json.load(f)


def _guardar(ruta, obj):
    tmp = ruta + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(obj, f, ensure_ascii=False, separators=(",", ":"))
    # archivo nuevo: no toca los enlaces duros de la beta
    os.replace(tmp, ruta)


def _sin_autores(x, cods):
    """Quita de las listas los elementos {autor|nombre: código oculto}.
    Devuelve (objeto, nº quitados)."""
    if isinstance(x, list):
        n, out = 0, []
        for v in x:
            if isinstance(v, dict) and (
                v.get("autor") in cods or v.get("nombre") in cods
            ):
                n += 1
                continue
            v, k = _sin_autores(v, cods)
            n += k
            out.append(v)
        return out, n
    if isinstance(x, dict):
        n = 0
        for k in list(x):
            x[k], j = _sin_autores(x[k], cods)
            n += j
        return x, n
    return x, 0


def aplicar(d, cods=None):
    """Quita de la carpeta publicada `d` (…/datos/botlab) los perfiles
    ocultos. Idempotente. Devuelve un resumen."""
    cods = ocultos() if cods is None else set(cods)
    res = {
        "ocultos": len(cods),
        "filas": 0,
        "puntos": 0,
        "fichas": 0,
        "menciones": 0,
    }
    if not cods or not os.path.isdir(d):
        return res
    f_ind = os.path.join(d, "indice.json")
    ind = _cargar(f_ind)
    quitar = sorted(i for i, f in enumerate(ind["filas"]) if f and f[0] in cods)
    if quitar:
        q = set(quitar)
        ind["filas"] = [f for i, f in enumerate(ind["filas"]) if i not in q]
        _guardar(f_ind, ind)
        res["filas"] = len(quitar)
        # pares [posición en filas, nº], hay que renumerar
        f_vc = os.path.join(d, "videos_cuentas.json")
        if os.path.exists(f_vc):
            import bisect

            vc = _cargar(f_vc)
            for v, a in vc.items():
                nuevo = []
                for j in range(0, len(a) - 1, 2):
                    if a[j] not in q:
                        nuevo += [
                            a[j] - bisect.bisect_left(quitar, a[j]),
                            a[j + 1],
                        ]
                vc[v] = nuevo
            _guardar(f_vc, vc)
    f_pt = os.path.join(d, "puntos.json")
    if os.path.exists(f_pt):
        pt = _cargar(f_pt)
        ids = pt.get("id", [])
        qp = {i for i, x in enumerate(ids) if x in cods}
        if qp:
            n = len(ids)
            for k, v in pt.items():
                if isinstance(v, list) and len(v) == n:
                    pt[k] = [x for i, x in enumerate(v) if i not in qp]
            _guardar(f_pt, pt)
            res["puntos"] = len(qp)
    nb = int(ind.get("bloques") or 0)
    if nb:
        pad = max(3, len(str(nb - 1)))
        for c in cods:
            f_b = os.path.join(
                d, "bloques", str(bloque_de(c, nb)).zfill(pad) + ".json"
            )
            if os.path.exists(f_b):
                b = _cargar(f_b)
                nb_ = [x for x in b if x.get("id") != c]
                if len(nb_) != len(b):
                    _guardar(f_b, nb_)
                    res["fichas"] += len(b) - len(nb_)
    for f_m in glob.glob(
        os.path.join(d, "menciones", "**", "*.json"), recursive=True
    ):
        m, n = _sin_autores(_cargar(f_m), cods)
        if n:
            _guardar(f_m, m)
            res["menciones"] += n
    return res


def comprobar(d, cods=None):
    """True si ninguno de los ocultos queda en lo publicado: buscador, bloque
    de su ficha, puntuaciones, menciones y posiciones de videos_cuentas."""
    cods = ocultos() if cods is None else set(cods)
    if not cods or not os.path.isdir(d):
        return True
    ind = _cargar(os.path.join(d, "indice.json"))
    if any(f and f[0] in cods for f in ind["filas"]):
        return False
    f_pt = os.path.join(d, "puntos.json")
    if os.path.exists(f_pt) and cods & set(_cargar(f_pt).get("id", [])):
        return False
    # videos_cuentas guarda posiciones en `filas`: tras quitar filas, todas
    # deben seguir dentro
    f_vc = os.path.join(d, "videos_cuentas.json")
    if os.path.exists(f_vc):
        n = len(ind["filas"])
        for a in _cargar(f_vc).values():
            if any(a[j] >= n for j in range(0, len(a) - 1, 2)):
                return False
    for f_m in glob.glob(
        os.path.join(d, "menciones", "**", "*.json"), recursive=True
    ):
        if _sin_autores(_cargar(f_m), cods)[1]:
            return False
    nb = int(ind.get("bloques") or 0)
    pad = max(3, len(str(nb - 1))) if nb else 3
    for c in cods:
        f_b = (
            os.path.join(
                d, "bloques", str(bloque_de(c, nb)).zfill(pad) + ".json"
            )
            if nb
            else ""
        )
        if (
            f_b
            and os.path.exists(f_b)
            and any(x.get("id") == c for x in _cargar(f_b))
        ):
            return False
    return True


def main():
    if "--lista" in sys.argv:
        for c, r in sorted(
            leer().items(), key=lambda kv: kv[1].get("fecha", "")
        ):
            print(
                f"{c}\t{r.get('red', '')}\t{r.get('estado', '')}\t{r.get('fecha', '')[:16]}\tpetición "
                f"{r.get('peticion', '')}"
            )
        return
    if "--aplicar" in sys.argv:
        # sin la carpeta privada no se sabe qué ocultar: no se publica
        if not os.path.isdir(DIR):
            sys.exit(
                "peticiones_ocultar: no encuentro la carpeta privada de "
                "peticiones (REALIDAD_PRIVADO). No se debe publicar."
            )
        # una línea ilegible podría ser un perfil oculto que dejaría de
        # ocultarse: no se publica hasta corregir el registro
        mal = []
        leer(mal)
        if mal:
            sys.exit(
                f"peticiones_ocultar: {len(mal)} línea(s) ilegible(s) en "
                f"{OCULTOS}. No se debe publicar."
            )
        d = sys.argv[sys.argv.index("--aplicar") + 1]
        r = aplicar(d)
        if not comprobar(d):
            sys.exit(
                f"peticiones_ocultar: ¡quedan perfiles ocultos en {d}! No "
                "se debe publicar."
            )
        print(
            f"{time.strftime('%Y-%m-%d %H:%M')} · ocultos cautelares: "
            f"{r['ocultos']} · quitados ahora en {d}: "
            f"{r['filas']} filas, {r['puntos']} puntuaciones, {r['fichas']} "
            f"fichas, {r['menciones']} menciones"
        )
        return
    sys.exit("uso: --aplicar <dir datos/botlab> | --lista")


if __name__ == "__main__":
    main()
