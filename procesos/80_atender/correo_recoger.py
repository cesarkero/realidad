#!/usr/bin/env python3
"""Recogida del correo de contacto@realidad.eu al registro de propuestas
(código: asistente:claude).

Cómo funciona (en pocas líneas):
- Abre la carpeta de contacto en modo lectura (EXAMINE, BODY.PEEK, por UID): no
  marca nada como leído ni cambia el buzón.
- Primero pide solo la cabecera, el tamaño y la fecha de llegada; los correos de
  más de 1 MB no se descargan
(quedan en el panel como «demasiado grande»). Un correo que falle no para la
tanda: queda visto y se sigue.
- Cada correo nuevo (por Message-ID, en correo_vistos.txt) pasa al mismo
  registro que el formulario:
$REALIDAD_PRIVADO/PETICIONES/entrada.jsonl (texto tal cual, sha256, banderas de
modelo/peticiones/reglas.csv, autenticación SPF/DKIM/DMARC según la cabecera
Authentication-Results del servidor del buzón) y contactos.jsonl (nombre,
correo, Message-ID para responder en el mismo hilo y si pide salir en los
créditos; privado, nunca se publica).
- Le pone prioridad: P0 retirada o rectificación de datos · P1 error · P2 mejora
  o fuente · P3 otro.
- Acuse y ocultación cautelar: si es una retirada (P0) que
  apunta a UN perfil de SOCIAL-LAB
con seudónimo y el correo pasa DMARC o DKIM alineado, ese perfil se oculta de
forma cautelar (procesos/80_atender/peticiones_ocultar.py, con tope diario). Es
la única acción automática que un correo provoca en la web. El acuse de recibo
es un borrador que crea procesos/80_atender/correo_borrador.py; nada se envía
solo.
- El texto es dato no fiable de terceros: no se ejecuta ni se siguen sus
  instrucciones.

Por qué Python y no R: imaplib y email (biblioteca estándar) leen IMAP y MIME de
forma fiable; en R no hay un lector de MIME mantenido. Lo mismo que
procesos/80_atender/peticiones.py, del que se reutilizan las banderas.

Credenciales: variables REALIDAD_IMAP_* que pone
procesos/80_atender/correo_lanzar.sh; nunca se imprimen.
Uso:  procesos/80_atender/correo_lanzar.sh procesos/80_atender/correo_recoger.py
      --seco        (solo cuenta; diagnóstico: --carpeta X, --carpetas)
procesos/80_atender/correo_lanzar.sh procesos/80_atender/correo_recoger.py
--guardar     (pasa los nuevos al registro; procesos/80_atender/peticiones.py lo
llama cada 10 min)"""

import email, email.header, email.policy, email.utils, hashlib, html, imaplib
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
VISTOS = os.path.join(DIR, "correo_vistos.txt")
MAX_TEXTO = 3000
# caracteres del cuerpo que se miran antes de las expresiones regulares
MAX_BRUTO = 100_000
MAX_CORREO = 1_000_000  # bytes: los mayores no se descargan
# servidor del buzón que firma Authentication-Results (solo se cree a esa
# cabecera; las demás las puede poner cualquiera). mailbox.org firma como
# «incoming_mbo» (visto con --seco el 2026-11-20)
SERVIDOR_AUTH = ("incoming_mbo",)

# tipo por el asunto (lo pone la plantilla de la web; si alguien escribe a mano,
# se mira también el texto) «[Análisis]»: solicitud de análisis de la propia
# cuenta en SOCIAL-LAB; entra en la lista solo si el
# usuario la aprueba
TIPOS = (
    ("analisis", r"\[\s*an[aá]lisis\s*\]"),
    (
        "retirada",
        r"\[\s*retirada\s*\]|\bretir|\bsuprim|\bborr[ae]|\beliminar|\brectific",
    ),
    (
        "error",
        r"\[\s*correcci[oó]n\s*\]|\berror\b|\bequivocad|\bincorrect|"
        r"\bfals[oa]\b|\bcorrig",
    ),
    ("mejora", r"\[\s*propuesta\s*\]"),
)
PRIORIDAD = {
    "retirada": "P0",
    "error": "P1",
    "mejora": "P2",
    "fuente": "P2",
    "analisis": "P2",
    "otra": "P3",
}
# apartados de la plantilla del correo (web/estilo/proponer.html)
APARTADOS = (
    ("pagina", r"P[aá]gina:"),
    ("texto", r"Qu[eé] propones o corriges:"),
    ("fuente", r"Fuente que lo respalda[^:\n]*:"),
    ("creditos", r"Cr[eé]ditos si se (?:aplica|cita)[^:\n]*:"),
    ("cuenta", r"Enlace a tu cuenta[^:\n]*:"),
)


# Correos automáticos (códigos de acceso, avisos de servicios,
# publicidad…): se reconocen solo por la cabecera (antes de descargar el cuerpo)
# con las reglas de modelo/peticiones/correo_automatico.csv y no entran en el
# registro: se anotan como vistos y se cuentan. Un asunto con la etiqueta de la
# plantilla de la web ([Propuesta], [Corrección], [Retirada], [Análisis],
# [Privacidad]) entra siempre.
ETIQUETA_WEB = re.compile(
    r"\[\s*(propuesta|correcci[oó]n|retirada|an[aá]lisis|privacidad)\s*\]", re.I
)


def reglas_automatico():
    import csv

    out = {
        "cabecera": [],
        "precedencia": [],
        "remitente": [],
        "dominio": [],
        "asunto": [],
    }
    ruta = os.path.join(RAIZ, "modelo", "peticiones", "correo_automatico.csv")
    if os.path.exists(ruta):
        for r in csv.DictReader(open(ruta, encoding="utf-8")):
            if r.get("tipo") in out and r.get("patron"):
                out[r["tipo"]].append(
                    r["patron"]
                    if r["tipo"] == "cabecera"
                    else re.compile(r["patron"], re.I)
                )
    return out


def automatico(cab, A):
    """Motivo si el correo es automático (aviso de una cuenta, código de
    acceso, publicidad); None si puede ser de una persona."""
    asunto = str(cab.get("Subject", ""))
    if ETIQUETA_WEB.search(asunto):
        return None
    for h in A["cabecera"]:
        v = cab.get(h)
        if v is not None and not (
            h == "Auto-Submitted" and str(v).strip().lower() == "no"
        ):
            return "cabecera " + h
    prec = str(cab.get("Precedence", "")).strip()
    if prec and any(p.search(prec) for p in A["precedencia"]):
        return "precedencia " + prec.lower()
    correo = email.utils.parseaddr(str(cab.get("From", "")))[1].lower()
    local, _, dominio = correo.partition("@")
    if any(p.search(local) for p in A["remitente"]):
        return "remitente automático"
    if any(p.search(dominio) for p in A["dominio"]):
        return "dominio de servicio " + dominio
    if any(p.search(asunto) for p in A["asunto"]):
        return "asunto automático"
    return None


def _modulo(nombre):
    """procesos/80_atender/<nombre>.py: peticiones.py (reglas() y
    banderas(), las mismas del formulario) y peticiones_ocultar.py."""
    return lib.modulo(nombre)


def tipo_de(asunto, texto=""):
    for t, pat in TIPOS:
        if re.search(pat, (asunto or "").lower()):
            return t
    return "error" if re.search(dict(TIPOS)["error"], texto.lower()) else "otra"


def asunto_de(cab):
    partes = email.header.decode_header(
        email.message_from_bytes(cab).get("Subject", "")
    )
    return "".join(
        p.decode(c or "utf-8", "replace") if isinstance(p, bytes) else p
        for p, c in partes
    )


def cuerpo_de(msg):
    """Texto del correo: la parte de texto plano (o el HTML sin etiquetas),
    sin las líneas citadas «>»."""
    parte = msg.get_body(preferencelist=("plain", "html"))
    if parte is None:
        return ""
    t = parte.get_content()[:MAX_BRUTO]
    if parte.get_content_type() == "text/html":
        t = html.unescape(
            re.sub(r"(?s)<(script|style).*?</\1>|<[^>]+>", " ", t)
        )
    t = "\n".join(
        l
        for l in t.replace("\r\n", "\n").split("\n")
        if not l.lstrip().startswith(">")
    )
    return "".join(c for c in t if c in "\n\t" or ord(c) >= 32).strip()[
        :MAX_TEXTO
    ]


MARCA_DEBAJO = re.compile(r"\n[ \t>]*─+\s*Escribe debajo\s*─+[ \t]*\n?")


def apartados(texto):
    """Separa los apartados de la plantilla; lo que no siga la plantilla
    queda entero en «texto». Plantilla: «[Desde <página> ·
    …]», una línea «── Escribe debajo ──» y, debajo, el texto libre (con
    «Créditos: nombre» al final si quiere salir; en [Análisis], el enlace a
    la cuenta). Las plantillas anteriores siguen valiendo."""
    m = MARCA_DEBAJO.search("\n" + texto)
    if m:
        cab, cuerpo = ("\n" + texto)[: m.start()], ("\n" + texto)[m.end() :]
        # firma del programa de correo
        cuerpo = re.split(r"\n\s*(?:--|—)\s*\n", cuerpo)[0].strip()
        out = {}
        pg = re.search(r"\[\s*Desde\s+(\S+)", cab)
        if pg:
            out["pagina"] = pg.group(1).rstrip("·").strip()
        cr = re.search(r"(?im)^\s*cr[eé]ditos\s*:\s*(.+?)\s*$", cuerpo)
        if cr:
            out["creditos"] = cr.group(1)
            cuerpo = (cuerpo[: cr.start()] + cuerpo[cr.end() :]).strip()
        if re.search(r"\[\s*An[aá]lisis", cab):
            cu = re.search(
                r"https?://\S+|(?:www\.)?(?:youtube\.com|x\.com|"
                r"twitter\.com)/\S+",
                cuerpo,
            )
            if cu:
                out["cuenta"] = cu.group(0)
        out["texto"] = cuerpo
        return out
    pos = sorted(
        (m.start(), m.end(), k)
        for k, pat in APARTADOS
        for m in [re.search(pat, texto)]
        if m
    )
    # sin plantilla: todo es texto, salvo el pie (lo que va tras una línea «—»)
    if not pos:
        return {"texto": re.split(r"\n\s*—", texto)[0].strip()}
    out = {}
    for i, (ini, fin, k) in enumerate(pos):
        hasta = pos[i + 1][0] if i + 1 < len(pos) else len(texto)
        out[k] = re.split(r"\n\s*—", texto[fin:hasta])[0].strip()
    # la página es una sola línea; lo que siga (plantillas antiguas) es texto
    if "pagina" in out:
        primera, _, resto = out["pagina"].partition("\n")
        out["pagina"] = primera.strip()
        if "texto" not in out and resto.strip():
            out["texto"] = resto.strip()
    return out


def autenticacion(msg, de):
    """SPF, DKIM y DMARC según la cabecera Authentication-Results del
    servidor del buzón (SERVIDOR_AUTH). Solo cuenta la de más arriba (la
    añade el servidor al recibir; las de debajo las puede escribir el
    remitente). `valida`: DMARC pass, o DKIM pass con un dominio de firma
    alineado con el del remitente (From)."""
    dom = de.rsplit("@", 1)[-1].lower() if "@" in de else ""
    out = {
        "servidor": "",
        "spf": "none",
        "dkim": "none",
        "dmarc": "none",
        "dkim_alineado": False,
        "valida": False,
    }
    for c in (msg.get_all("Authentication-Results") or [])[:1]:
        c = " ".join(str(c).split())
        serv = c.split(";", 1)[0].strip().lower()
        if serv not in SERVIDOR_AUTH:
            continue
        out["servidor"] = serv[:80]
        for k in ("spf", "dkim", "dmarc"):
            m = re.search(rf"\b{k}=(\w+)", c, re.I)
            if m and out[k] != "pass":
                out[k] = m.group(1).lower()
        for m in re.finditer(
            r"\bdkim=pass\b[^;]*?\bheader\.(?:d|i)=@?([\w.-]+)", c, re.I
        ):
            d = m.group(1).lower()
            if dom and (
                dom == d or dom.endswith("." + d) or d.endswith("." + dom)
            ):
                out["dkim_alineado"] = True
    out["valida"] = out["dmarc"] == "pass" or out["dkim_alineado"]
    return out


def conectar():
    srv, usu, cla = (
        os.environ.get(k, "")
        for k in (
            "REALIDAD_IMAP_SERVIDOR",
            "REALIDAD_IMAP_USUARIO",
            "REALIDAD_IMAP_CLAVE",
        )
    )
    falta = [
        k
        for k, v in (("SERVIDOR", srv), ("USUARIO", usu), ("CLAVE", cla))
        if not v
    ]
    if falta:
        sys.exit(
            "correo_recoger: falta en .env REALIDAD_IMAP_"
            + ", REALIDAD_IMAP_".join(falta)
        )
    try:
        M = imaplib.IMAP4_SSL(srv, 993, timeout=30)
        M.login(usu, cla)
    except Exception as e:
        sys.exit(
            f"correo_recoger: no se pudo entrar ({type(e).__name__}); "
            "revisa servidor y credenciales"
        )
    return M


def carpetas(M):
    ok, lst = M.list()
    for l in lst or []:
        nombre = (
            l.decode("utf-8", "replace")
            .rsplit(' "/" ', 1)[-1]
            .rsplit(' "." ', 1)[-1]
            .strip()
        )
        ok, st = M.status(
            nombre if nombre.startswith('"') else f'"{nombre}"', "(MESSAGES)"
        )
        print(
            " ",
            nombre,
            (st[0].decode() if ok == "OK" else "?")
            .split("MESSAGES")[-1]
            .strip(" )"),
        )


def cabecera(M, uid):
    """Cabecera, tamaño y fecha de llegada (INTERNALDATE) de un correo, sin
    descargar el cuerpo."""
    ok, r = M.uid("FETCH", uid, "(RFC822.SIZE INTERNALDATE BODY.PEEK[HEADER])")
    meta = (
        b" ".join(x[0] if isinstance(x, tuple) else x for x in r if x)
        if ok == "OK"
        else b""
    )
    cab = (
        next((x[1] for x in r if isinstance(x, tuple)), b"")
        if ok == "OK"
        else b""
    )
    m = re.search(rb"RFC822\.SIZE (\d+)", meta)
    t = imaplib.Internaldate2tuple(meta) if b"INTERNALDATE" in meta else None
    return cab, int(m.group(1)) if m else 0, time.mktime(t) if t else None


def seco(M, uids):
    cuenta, servidores = {}, set()
    for u in uids:
        cab, tam, _ = cabecera(M, u)
        msg = email.message_from_bytes(cab, policy=email.policy.default)
        t = tipo_de(asunto_de(cab))
        cuenta[t] = cuenta.get(t, 0) + 1
        if "contacto@realidad.eu" in cab.decode("utf-8", "replace").lower():
            cuenta["dirigidos al alias"] = (
                cuenta.get("dirigidos al alias", 0) + 1
            )
        if tam > MAX_CORREO:
            cuenta["demasiado grandes"] = cuenta.get("demasiado grandes", 0) + 1
        a = autenticacion(
            msg, email.utils.parseaddr(str(msg.get("From", "")))[1]
        )
        k = (
            "autenticación válida (DMARC o DKIM alineado): "
            f"{'sí' if a['valida'] else 'no'} · spf={a['spf']} "
            f"dkim={a['dkim']} dmarc={a['dmarc']}"
        )
        cuenta[k] = cuenta.get(k, 0) + 1
        k = (
            "cabeceras Authentication-Results por correo: "
            f"{len(msg.get_all('Authentication-Results') or [])}"
        )
        cuenta[k] = cuenta.get(k, 0) + 1
        servidores |= {
            " ".join(str(c).split()).split(";", 1)[0].strip().lower()[:60]
            for c in msg.get_all("Authentication-Results") or []
        }
    for t in sorted(cuenta):
        print(f"  {t}: {cuenta[t]}")
    print(
        "  servidores en Authentication-Results:",
        ", ".join(sorted(servidores)) or "ninguno",
    )


def fecha_de(msg, llegada):
    """Fecha del correo; si falta o se aleja más de un día de la de llegada
    al buzón, vale la de llegada."""
    try:
        t = email.utils.parsedate_to_datetime(msg["Date"]).timestamp()
    except Exception:
        t = None
    if llegada and (t is None or abs(t - llegada) > 86400):
        t = llegada
    return time.strftime(
        "%Y-%m-%dT%H:%M:%S%z", time.localtime(t or time.time())
    )


def guardar(M, uids):
    P, O = _modulo("peticiones"), _modulo("peticiones_ocultar")
    R = P.reglas()
    remitente = os.environ.get(
        "REALIDAD_CORREO_REMITENTE", "contacto@realidad.eu"
    ).lower()
    vistos = (
        set(open(VISTOS, encoding="utf-8").read().split())
        if os.path.exists(VISTOS)
        else set()
    )
    previas = {P.norma(p.get("texto", "")) for p in P.leer_todas()}
    nuevos = fallos = ocultados = automaticos = 0
    bloq = P.bloqueados()
    A = reglas_automatico()
    for u in uids:
        # ilegible en una tanda anterior: no se reintenta
        if f"uid-{u.decode()}" in vistos:
            continue
        try:
            cab, tam, llegada = cabecera(M, u)
            mcab = email.message_from_bytes(cab, policy=email.policy.default)
            mid = hashlib.sha256(
                (
                    mcab.get("Message-ID") or hashlib.sha256(cab).hexdigest()
                ).encode()
            ).hexdigest()[:24]
            if mid in vistos:
                continue
            # visto antes de procesarlo: un correo raro no bloquea
            # las tandas siguientes
            vistos.add(mid)
            # aviso de una cuenta, código de acceso o publicidad:
            # no entra en el registro
            if automatico(mcab, A):
                automaticos += 1
                continue
            grande = tam > MAX_CORREO
            raw = cab
            if not grande:
                ok, r = M.uid("FETCH", u, "(BODY.PEEK[])")
                raw = (
                    next((x[1] for x in r if isinstance(x, tuple)), b"")
                    if ok == "OK"
                    else cab
                )
            msg = email.message_from_bytes(raw, policy=email.policy.default)
            nombre_de, correo = email.utils.parseaddr(str(msg.get("From", "")))
            propio = correo.lower() == remitente
            asunto = str(msg.get("Subject", ""))[:200]
            texto = "" if grande else cuerpo_de(msg)
            a = apartados(texto)
            tipo = tipo_de(asunto, texto)
            cred = " ".join(a.get("creditos", "").split())[:80]
            citar = bool(cred) and not re.fullmatch(
                r"(?i)[«\"']?no[»\"']?\.?", cred
            )
            fecha = fecha_de(msg, llegada)
            rid = (
                time.strftime(
                    "%Y%m%d-%H%M%S",
                    time.strptime(fecha[:19], "%Y-%m-%dT%H:%M:%S"),
                )
                + "-"
                + mid[:6]
            )
            cuerpo = a.get("texto") or texto
            if a.get("fuente"):
                cuerpo += "\n\nFuente que cita: " + a["fuente"]
            if a.get("cuenta"):
                cuerpo += (
                    "\n\nCuenta (para comprobar que es suya): " + a["cuenta"]
                )
            reg = {
                "id": rid,
                "recibida": fecha,
                "canal": "correo",
                "asunto": asunto,
                "tipo": tipo,
                "prioridad": PRIORIDAD[tipo],
                "texto": cuerpo,
                "pagina": a.get("pagina", "")[:300],
                "tiene_contacto": bool(correo),
                "citar": citar,
                "creditos": cred if citar else "",
                "autenticacion": autenticacion(msg, correo),
                "reglas": "regla:peticiones-v2",
            }
            if a.get("cuenta"):
                # el enlace (primera palabra); en el panel y,
                # si se aprueba, en solicitantes
                reg["cuenta"] = a["cuenta"].split()[0][:300]
            reg["banderas"], descarte = P.banderas(
                asunto + "\n" + cuerpo, R, previas
            )
            if grande:
                reg["banderas"].insert(
                    0,
                    {
                        "bandera": "demasiado_grande",
                        "gravedad": "media",
                        "regla": "codigo",
                        "nota": f"Más de 1 MB ({tam // 1000} kB): no se "
                        "descarga; míralo en el buzón",
                    },
                )
                descarte = descarte + ["demasiado grande"]
            if propio:
                reg["banderas"].insert(
                    0,
                    {
                        "bandera": "remitente_propio",
                        "gravedad": "alta",
                        "regla": "codigo",
                        "nota": "El remitente es la propia dirección de "
                        "contacto: prueba nuestra o suplantación",
                    },
                )
                descarte = descarte + ["remitente propio"]
            if (
                any(b["bandera"] == "retirada" for b in reg["banderas"])
                and tipo != "analisis"
            ):
                reg["tipo"], reg["prioridad"] = "retirada", "P0"
            es_bloq = bool(correo) and P.huella_correo(correo) in bloq
            # remitente bloqueado desde el panel: se guarda como
            # prueba y nada más
            if es_bloq:
                descarte, reg["prioridad"] = ["remitente bloqueado"], "P3"
            reg["estado"] = (
                ("descartada automáticamente: " + ", ".join(descarte))
                if descarte and reg["prioridad"] != "P0"
                else "nueva"
            )
            # Fase 4: ocultación cautelar (solo P0, nunca de remitentes
            # bloqueados ni de la dirección propia)
            if reg["prioridad"] == "P0" and not es_bloq and not propio:
                cod, red, motivo = O.evaluar(
                    asunto, a.get("pagina", ""), a.get("cuenta", "")
                )
                hecho = False
                if cod and not reg["autenticacion"]["valida"]:
                    motivo = (
                        "el correo no pasa DMARC ni DKIM alineado: "
                        "solo acuse; decide tú"
                    )
                elif cod:
                    hecho, motivo = O.ocultar(cod, red, rid)
                reg["cautelar"] = {
                    "codigo": cod or "",
                    "oculto": hecho,
                    "motivo": motivo,
                }
                ocultados += hecho
            reg["sha256"] = hashlib.sha256(raw).hexdigest()
            msgid = str(msg.get("Message-ID", "")).strip()
            con = {
                "id": rid,
                "nombre": cred if citar else (nombre_de or ""),
                "correo": correo,
                "contacto": "",
                "mayor14": None,
                "message_id": msgid
                if re.fullmatch(r"<[^<>\s]{3,250}>", msgid)
                else "",
                "consentimiento": {
                    "citar_nombre": True,
                    "fecha": fecha,
                    "politica": P.POLITICA,
                    "texto": "Escribió este nombre en «Créditos si se "
                    "aplica» del correo",
                }
                if citar
                else None,
                "borrar_antes_de": time.strftime(
                    "%Y-%m-%d", time.localtime(time.time() + 365 * 86400)
                ),
            }
            os.makedirs(DIR, exist_ok=True)
            for ruta, obj in ((P.ENTRADA, reg), (P.CONTACTOS, con)):
                with open(ruta, "a", encoding="utf-8") as f:
                    f.write(json.dumps(obj, ensure_ascii=False) + "\n")
                os.chmod(ruta, 0o600)
            previas.add(P.norma(cuerpo))
            nuevos += 1
        # sin datos del correo en el registro de errores
        except Exception as e:
            fallos += 1
            vistos.add(f"uid-{u.decode()}")
            print(
                "correo_recoger: un correo no se pudo leer "
                f"({type(e).__name__}); queda visto y se sigue",
                file=sys.stderr,
            )
    with open(VISTOS, "w", encoding="utf-8") as f:
        f.write("\n".join(sorted(vistos)) + "\n")
    os.chmod(VISTOS, 0o600)
    # en la web local enseguida; en la pública, en la siguiente subida
    # (publicar_minipc.sh lo vuelve a aplicar)
    if ocultados:
        try:
            O.aplicar(os.path.join(RAIZ, "web", "_site", "datos", "botlab"))
        except Exception as e:
            print(
                "correo_recoger: el filtro local de ocultos falló "
                f"({type(e).__name__}); se aplicará al publicar",
                file=sys.stderr,
            )
    print(
        f"{time.strftime('%Y-%m-%d %H:%M')} · correo: {nuevos} nuevos al "
        f"registro, {automaticos} automáticos fuera ({len(uids)} en la "
        "carpeta)"
        + (f", {fallos} ilegibles" if fallos else "")
        + (
            f", {ocultados} perfiles ocultos de forma cautelar"
            if ocultados
            else ""
        )
    )


def main():
    if not ({"--seco", "--guardar", "--carpetas"} & set(sys.argv)):
        sys.exit("uso: --seco | --guardar | --carpetas")
    M = conectar()
    try:
        if "--carpetas" in sys.argv:
            return carpetas(M)
        carpeta = os.environ.get("REALIDAD_IMAP_CARPETA") or "INBOX"
        if "--carpeta" in sys.argv:
            carpeta = sys.argv[sys.argv.index("--carpeta") + 1]
        ok, _ = M.select(f'"{carpeta}"', readonly=True)
        if ok != "OK":
            sys.exit(
                f"correo_recoger: no existe la carpeta «{carpeta}» (mira "
                "--carpetas)"
            )
        ok, datos = M.uid("SEARCH", None, "ALL")
        uids = datos[0].split() if ok == "OK" and datos and datos[0] else []
        if "--guardar" in sys.argv:
            guardar(M, uids)
        else:
            print(
                f"Prueba en seco correcta: carpeta «{carpeta}», {len(uids)} "
                "correos (modo lectura, nada marcado como leído)."
            )
            seco(M, uids)
    finally:
        try:
            M.logout()
        except Exception:
            pass


if __name__ == "__main__":
    main()
