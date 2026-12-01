#!/usr/bin/env python3
"""Borradores de respuesta en la carpeta Borradores de contacto@realidad.eu
(código: asistente:claude).

NUNCA envía nada: crea borradores (IMAP APPEND con la marca \\Draft) que el
usuario revisa y envía desde el webmail.
- Acuse de recibo de cada retirada o rectificación (P0) que llega por correo
  (modelo/correo/acuse_retirada.txt).
- Agradecimiento al marcar «Hecho» en el panel
  (modelo/correo/agradecimiento.txt): primera línea de la nota del usuario
y enlace a la página. Si se deshace el «Hecho», el borrador se borra de
Borradores (si sigue allí). Reglas: solo plantillas fijas (nada del texto
recibido); destinatario comprobado con parseaddr; ninguna cabecera con saltos de
línea (email.message las rechaza y además se comprueba); responde en el mismo
hilo (In-Reply-To/References con el Message-ID original); como mucho un borrador
vivo de cada tipo por propuesta (borradores.jsonl, solo se añade); nunca a
remitentes bloqueados, a la dirección propia ni a lo descartado automáticamente.

Credenciales: las de procesos/80_atender/correo_lanzar.sh (nunca se imprimen).
Uso:  procesos/80_atender/correo_lanzar.sh
      procesos/80_atender/correo_borrador.py --pendientes        (lo lanzan el
      panel y procesos/80_atender/peticiones.py)
procesos/80_atender/correo_lanzar.sh procesos/80_atender/correo_borrador.py
--pendientes --seco (qué haría y el texto, sin destinatarios; sin conectar)
procesos/80_atender/correo_lanzar.sh procesos/80_atender/correo_borrador.py
--prueba            (un borrador de prueba a la propia dirección)
procesos/80_atender/correo_lanzar.sh procesos/80_atender/correo_borrador.py
--borrar-prueba     (lo quita de Borradores)"""

import email.message, email.policy, email.utils, fcntl, imaplib
import json, os, re, sys, time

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
LEDGER = os.path.join(DIR, "borradores.jsonl")
PLANTILLAS = os.path.join(RAIZ, "modelo", "correo")
# acuses solo de lo recibido desde que existe la fase 4
ACUSE_DESDE = "2026-11-20"
RX_CORREO = re.compile(r"[^\s@<>,;:\"'()\[\]\\]+@[A-Za-z0-9.-]+\.[A-Za-z]{2,}")
RX_MSGID = re.compile(r"<[^<>\s]{3,250}>")
RX_PAGINA = re.compile(
    r"(?:https?://)?((?:www\.|beta\.)?realidad\.eu/[\w\-./]*(?:\?[\w=&%\-.]*)?)"
)
CREDITOS = (
    "\nComo pediste, tu nombre aparece en «Mejoras de la comunidad»: "
    "https://realidad.eu/about.html#comunidad\nSi quieres quitarlo, "
    "responde a este correo.\n"
)


def _modulo(nombre):
    return lib.modulo(nombre)


def plantilla(nombre):
    asunto, _, cuerpo = (
        open(os.path.join(PLANTILLAS, nombre), encoding="utf-8")
        .read()
        .partition("\n")
    )
    return asunto.removeprefix("Asunto:").strip(), cuerpo


def destinatario(correo):
    """La dirección, solo si es una dirección simple y válida; si no, None."""
    _, d = email.utils.parseaddr(correo or "")
    return (
        d
        if d and RX_CORREO.fullmatch(d) and not re.search(r"[\r\n]", d)
        else None
    )


def pagina_segura(p):
    m = RX_PAGINA.fullmatch((p or "").strip())
    return "https://" + m.group(1) if m else "https://realidad.eu/"


def en_comunidad(pid):
    """Si el usuario ya publicó esta propuesta en Comunidad con el nombre
    (comunidad.jsonl, vale la última línea)."""
    r, f = {}, os.path.join(DIR, "comunidad.jsonl")
    if pid and os.path.exists(f):
        for l in open(f, encoding="utf-8"):
            try:
                d = json.loads(l)
            except ValueError:
                continue
            if d.get("id") == pid:
                r = d
    return bool(r.get("publicar") and r.get("con_nombre"))


def componer(tipo, reg, con, nota, remitente):
    """Mensaje de una plantilla fija. `nota`: lo que escribió el usuario en
    el panel (solo su primera línea)."""
    a_quien = destinatario(con.get("correo", ""))
    if not a_quien:
        raise ValueError("destinatario no válido")
    if tipo == "acuse":
        asunto, cuerpo = plantilla("acuse_retirada.txt")
    else:
        asunto, cuerpo = plantilla("agradecimiento.txt")
        cambio = (
            next(
                (l.strip() for l in (nota or "").splitlines() if l.strip()), ""
            )
            or "Hemos aplicado el cambio que propusiste."
        )
        cuerpo = (
            cuerpo.replace("{cambio}", cambio[:300])
            .replace("{pagina}", pagina_segura(reg.get("pagina", "")))
            .replace(
                "{creditos}",
                CREDITOS
                if con.get("consentimiento")
                and reg.get("citar")
                and en_comunidad(reg.get("id", ""))
                else "",
            )
        )
    m = email.message.EmailMessage(policy=email.policy.SMTP)
    for k, v in (
        ("From", f"realidad <{remitente}>"),
        ("To", a_quien),
        ("Subject", asunto),
    ):
        if re.search(r"[\r\n]", v):
            raise ValueError("salto de línea en una cabecera")
        m[k] = v
    m["Date"] = email.utils.formatdate(localtime=True)
    m["Message-ID"] = email.utils.make_msgid(domain=remitente.split("@")[-1])
    orig = con.get("message_id", "")
    if orig and RX_MSGID.fullmatch(orig):
        m["In-Reply-To"] = orig
        m["References"] = orig
    m.set_content(cuerpo)
    return m


def leer_ledger():
    """Último estado de cada (propuesta, tipo)."""
    return lib.ultimo(LEDGER, lambda d: (d["id"], d["tipo"]))


def anotar(pid, tipo, mid, estado):
    with open(LEDGER, "a", encoding="utf-8") as f:
        f.write(
            json.dumps(
                {
                    "id": pid,
                    "tipo": tipo,
                    "message_id": mid,
                    "estado": estado,
                    "fecha": time.strftime("%Y-%m-%d %H:%M"),
                }
            )
            + "\n"
        )
    os.chmod(LEDGER, 0o600)


def tareas(remitente):
    """Qué borradores faltan y cuáles sobran: ([(tipo, reg, con, nota)],
    [(pid, tipo, message_id)])."""
    P = _modulo("peticiones")
    cont, est, bloq, led = (
        P.leer_contactos(),
        P.leer_estados(),
        P.bloqueados(),
        leer_ledger(),
    )
    crear, borrar = [], []
    for p in P.leer_todas():
        pid, con = p.get("id", ""), cont.get(p.get("id", "")) or {}
        correo = destinatario(con.get("correo", ""))
        apto = (
            bool(correo)
            and correo.lower() != remitente
            and P.huella_correo(correo) not in bloq
        )
        estado = est.get(pid, {}).get("estado", "")
        vivo = lambda t: led.get((pid, t), {}).get("estado") == "creado"
        if (
            apto
            and P.prioridad(p) == "P0"
            and p.get("canal") == "correo"
            and p.get("recibida", "") >= ACUSE_DESDE
            and not p.get("estado", "").startswith("descartada")
            and (pid, "acuse") not in led
        ):
            crear.append(("acuse", p, con, ""))
        # agradecimientos: los envía
        # procesos/80_atender/correo_respuestas.py (un correo como mucho, al
        # final); aquí solo acuses
        if estado != "implementada" and vivo("gracias"):
            borrar.append(
                (pid, "gracias", led[(pid, "gracias")].get("message_id", ""))
            )
    return crear, borrar


def carpeta_borradores(M):
    """La carpeta con el atributo \\Drafts (RFC 6154); si el servidor no lo
    dice, «Drafts»."""
    ok, lst = M.list()
    for l in lst or []:
        l = l.decode("utf-8", "replace")
        if "\\Drafts" in l:
            nombre = l.rsplit(' "/" ', 1)[-1].rsplit(' "." ', 1)[-1].strip()
            return nombre if nombre.startswith('"') else f'"{nombre}"'
    return '"Drafts"'


def guardar_borrador(M, carpeta, m):
    ok, r = M.append(
        carpeta,
        r"(\Draft \Seen)",
        imaplib.Time2Internaldate(time.time()),
        m.as_bytes(),
    )
    if ok != "OK":
        raise RuntimeError("APPEND rechazado")


def quitar_borrador(M, carpeta, mid):
    """Borra de Borradores el borrador con ese Message-ID (solo ese).
    Devuelve cuántos encontró."""
    if not RX_MSGID.fullmatch(mid or ""):
        return 0
    ok, _ = M.select(carpeta)
    ok, d = M.uid("SEARCH", None, "HEADER", "Message-ID", f'"{mid}"')
    uids = d[0].split() if ok == "OK" and d and d[0] else []
    for u in uids:
        M.uid("STORE", u, "+FLAGS", r"(\Deleted)")
        try:
            M.uid("EXPUNGE", u)  # UIDPLUS: solo ese mensaje
        except imaplib.IMAP4.error:
            # queda marcado como borrado; el webmail no lo enseña
            pass
    return len(uids)


def main():
    rem = os.environ.get("REALIDAD_CORREO_REMITENTE", "").lower()
    seco = "--seco" in sys.argv
    if not rem and not seco:
        sys.exit("correo_borrador: falta REALIDAD_CORREO_REMITENTE en .env")
    rem = rem or "contacto@realidad.eu"
    os.makedirs(DIR, exist_ok=True)
    cerrojo = open(os.path.join(DIR, ".borrador.lock"), "w")
    # el panel y el bucle de 10 minutos no crean el mismo borrador dos veces
    fcntl.flock(cerrojo, fcntl.LOCK_EX)
    if "--prueba" in sys.argv or "--borrar-prueba" in sys.argv:
        R = _modulo("correo_recoger")
        M = R.conectar()
        try:
            carpeta = carpeta_borradores(M)
            if "--borrar-prueba" in sys.argv:
                led = leer_ledger().get(("prueba", "gracias"), {})
                n = quitar_borrador(M, carpeta, led.get("message_id", ""))
                anotar(
                    "prueba", "gracias", led.get("message_id", ""), "retirado"
                )
                return print(f"Borrador de prueba quitado de {carpeta}: {n}")
            m = componer(
                "gracias",
                {"pagina": "realidad.eu/about.html", "citar": False},
                {"correo": rem},
                "Esto es una PRUEBA del borrador de agradecimiento: bórralo.",
                rem,
            )
            m.replace_header("Subject", "[PRUEBA, borrar] " + m["Subject"])
            guardar_borrador(M, carpeta, m)
            anotar("prueba", "gracias", m["Message-ID"], "creado")
            return print(
                f"Borrador de prueba creado en {carpeta} (de y para la "
                "propia dirección). Quítalo con --borrar-prueba."
            )
        finally:
            M.logout()
    if "--pendientes" not in sys.argv:
        sys.exit("uso: --pendientes [--seco] | --prueba | --borrar-prueba")
    crear, borrar = tareas(rem)
    if seco:
        for tipo, p, con, nota in crear:
            m = componer(tipo, p, con, nota, rem)
            m.replace_header("To", "destinatario@oculto.invalid")
            print(f"--- crearía {tipo} para {p['id']}\n{m.as_string()}")
        for pid, tipo, mid in borrar:
            print(f"--- quitaría el borrador {tipo} de {pid}")
        return print(
            f"en seco: {len(crear)} por crear, {len(borrar)} por quitar"
        )
    if not crear and not borrar:
        return
    R = _modulo("correo_recoger")
    M = R.conectar()
    hechos = fallos = 0
    try:
        carpeta = carpeta_borradores(M)
        for tipo, p, con, nota in crear:
            try:
                m = componer(tipo, p, con, nota, rem)
                guardar_borrador(M, carpeta, m)
                anotar(p["id"], tipo, m["Message-ID"], "creado")
                hechos += 1
            except Exception as e:
                fallos += 1
                print(
                    f"correo_borrador: {tipo} de {p.get('id', '')} no se "
                    f"creó ({type(e).__name__})",
                    file=sys.stderr,
                )
        for pid, tipo, mid in borrar:
            quitar_borrador(M, carpeta, mid)
            anotar(pid, tipo, mid, "retirado")
    finally:
        try:
            M.logout()
        except Exception:
            pass
    print(
        f"{time.strftime('%Y-%m-%d %H:%M')} · borradores: {hechos} creados, "
        f"{len(borrar)} quitados" + (f", {fallos} fallidos" if fallos else "")
    )


if __name__ == "__main__":
    main()
