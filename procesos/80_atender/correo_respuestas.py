#!/usr/bin/env python3
"""Respuesta automática a quien hizo una propuesta (código: asistente:claude).

Criterio: la persona recibe como mucho un correo, siempre al final:
- Corrección o mejora aplicada que no va a los créditos: agradecimiento corto
  (modelo/correo/agradecimiento.txt), sin más
detalle, ESPERA_H horas después de marcarla «Hecho» en el panel (ese plazo deja
decidir antes si va a los créditos).
- Aportación publicada en «Mejoras de la comunidad» desde el panel: en lugar del
  anterior, el correo que reconoce la
aportación, con el texto publicado y el enlace a los créditos
(modelo/correo/creditos.txt). Se envía solo (SMTP como contacto@realidad.eu),
con plantillas fijas (nada del texto recibido) y en el mismo hilo. Nunca a:
propuestas no aplicadas, rechazadas o descartadas, remitentes bloqueados, la
dirección propia, correos sin autenticación válida (DMARC o DKIM alineado: el
remitente podría ser falso) ni «Hecho» marcados antes de ENVIO_DESDE. Un correo
por propuesta como mucho (respuestas.jsonl, solo se añade). En el panel
se puede decidir antes del plazo: «Solo agradecimiento»
(línea estado «decidido», tipo «gracias»: se envía ya) o «No escribirle» (tipo
«ninguno»: no se envía); «Volver a decidir» (estado «reabierto») devuelve al
comportamiento por defecto. Los acuses de retiradas siguen como borradores
(procesos/80_atender/correo_borrador.py).

Uso:  procesos/80_atender/correo_lanzar.sh
      procesos/80_atender/correo_respuestas.py --pendientes          (lo lanza
      procesos/80_atender/peticiones.py)
procesos/80_atender/correo_lanzar.sh procesos/80_atender/correo_respuestas.py
--pendientes --seco   (qué enviaría, sin destinatarios ni conexión)"""

import email.message, email.policy, email.utils, json, os, re
import smtplib, ssl, sys, time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import peticiones_lib as lib  # noqa: E402

RAIZ = os.path.realpath(
    os.path.join(os.path.dirname(os.path.realpath(__file__)), "..", "..")
)
PRIV = os.environ.get(
    "REALIDAD_PRIVADO", os.path.expanduser("~/.realidad-privado")
)
DIR = os.path.join(PRIV, "PETICIONES")
LEDGER = os.path.join(DIR, "respuestas.jsonl")
ENVIO_DESDE = "2026-11-23 12:00"  # «Hecho» anteriores: no se responden
ESPERA_H = 24
TOPE_TANDA = 20


def _modulo(nombre):
    return lib.modulo(nombre)


def leer_jsonl(ruta):
    return lib.ultimo(ruta)


def anotar(pid, tipo, mid, estado, motivo=""):
    with open(LEDGER, "a", encoding="utf-8") as f:
        f.write(
            json.dumps(
                {
                    "id": pid,
                    "tipo": tipo,
                    "message_id": mid,
                    "estado": estado,
                    "motivo": motivo,
                    "fecha": time.strftime("%Y-%m-%d %H:%M"),
                },
                ensure_ascii=False,
            )
            + "\n"
        )
    os.chmod(LEDGER, 0o600)


def estado_respuesta(p, con, est, com, bloq, remitente, B, P, led=None):
    """(acción, motivo): ('creditos'|'gracias', '') si toca enviar ya;
    ('esperar', cuándo) o ('no', por qué). led: última línea de
    respuestas.jsonl para esta propuesta (decisión del panel)."""
    led = led or {}
    pid = p.get("id", "")
    s = est.get(pid, {})
    if s.get("estado") != "implementada":
        return "no", "no está «Hecho»"
    if (s.get("fecha") or "") < ENVIO_DESDE:
        return "no", "«Hecho» anterior al envío automático"
    correo = B.destinatario(con.get("correo", ""))
    if not correo:
        return "no", "sin dirección de correo válida"
    if (
        correo.lower() == remitente
        or P.huella_correo(correo) in bloq
        or p.get("estado", "").startswith("descartada")
    ):
        return "no", "remitente propio, bloqueado o descartado"
    if p.get("canal") == "correo" and not (p.get("autenticacion") or {}).get(
        "valida"
    ):
        return (
            "no",
            "el correo no pasa DMARC ni DKIM alineado: el remitente podría "
            "ser falso",
        )
    if led.get("estado") == "decidido" and led.get("tipo") == "ninguno":
        return "no", f"decidiste no escribirle ({led.get('fecha', '')})"
    c = com.get(pid) or {}
    if c.get("publicar") and (c.get("texto") or "").strip():
        return "creditos", ""
    if led.get("estado") == "decidido" and led.get("tipo") == "gracias":
        return "gracias", ""
    hecho = time.mktime(time.strptime(s["fecha"][:16], "%Y-%m-%d %H:%M"))
    if time.time() - hecho < ESPERA_H * 3600:
        return "esperar", time.strftime(
            "%Y-%m-%d %H:%M", time.localtime(hecho + ESPERA_H * 3600)
        )
    return "gracias", ""


def componer(tipo, p, con, c, remitente, B):
    asunto, cuerpo = B.plantilla(
        "creditos.txt" if tipo == "creditos" else "agradecimiento.txt"
    )
    if tipo == "creditos":
        n = (
            B._modulo("peticiones").nombre_creditos(con.get("nombre", ""))
            if c.get("con_nombre")
            else ""
        )
        texto = " ".join((c.get("texto") or "").split())[:300]
        cuerpo = cuerpo.replace("{texto}", texto).replace(
            "{nombre}", f"\n(con el nombre «{n}»)" if n else ""
        )
    m = email.message.EmailMessage(policy=email.policy.SMTP)
    for k, v in (
        ("From", f"realidad <{remitente}>"),
        ("To", B.destinatario(con.get("correo", ""))),
        ("Subject", asunto),
    ):
        if not v or re.search(r"[\r\n]", v):
            raise ValueError("cabecera no válida")
        m[k] = v
    m["Date"] = email.utils.formatdate(localtime=True)
    m["Message-ID"] = email.utils.make_msgid(domain=remitente.split("@")[-1])
    orig = con.get("message_id", "")
    if orig and B.RX_MSGID.fullmatch(orig):
        m["In-Reply-To"] = orig
        m["References"] = orig
    m.set_content(cuerpo)
    return m


def main():
    if "--pendientes" not in sys.argv:
        sys.exit("uso: --pendientes [--seco]")
    seco = "--seco" in sys.argv
    P, B = _modulo("peticiones"), _modulo("correo_borrador")
    remitente = os.environ.get(
        "REALIDAD_CORREO_REMITENTE", "contacto@realidad.eu"
    ).lower()
    cont, est, bloq = P.leer_contactos(), P.leer_estados(), P.bloqueados()
    com = leer_jsonl(os.path.join(DIR, "comunidad.jsonl"))
    led = leer_jsonl(LEDGER)
    hechas = {k for k, d in led.items() if d.get("estado") == "enviado"}
    tareas = []
    for p in P.leer_todas():
        pid = p.get("id", "")
        # como mucho un correo por propuesta
        if pid in hechas:
            continue
        accion, motivo = estado_respuesta(
            p,
            cont.get(pid) or {},
            est,
            com,
            bloq,
            remitente,
            B,
            P,
            led.get(pid),
        )
        if accion in ("creditos", "gracias"):
            tareas.append((accion, p, cont.get(pid) or {}, com.get(pid) or {}))
    tareas = tareas[:TOPE_TANDA]
    if seco:
        for t, p, con, c in tareas:
            print(f"{p['id']}: enviaría «{t}»")
        print(
            f"{len(tareas)} correos pendientes (prueba en seco: nada enviado)"
        )
        return
    if not tareas:
        return
    srv, usu, cla = (
        os.environ.get(k, "")
        for k in (
            "REALIDAD_SMTP_SERVIDOR",
            "REALIDAD_IMAP_USUARIO",
            "REALIDAD_IMAP_CLAVE",
        )
    )
    if not (srv and usu and cla):
        sys.exit("correo_respuestas: faltan credenciales de envío en .env")
    enviados = 0
    with smtplib.SMTP_SSL(
        srv, 465, context=ssl.create_default_context(), timeout=30
    ) as s:
        s.login(usu, cla)
        for t, p, con, c in tareas:
            try:
                m = componer(t, p, con, c, remitente, B)
                s.send_message(m)
                anotar(p["id"], t, m["Message-ID"], "enviado")
                enviados += 1
            except Exception as e:
                anotar(p["id"], t, "", "fallo", type(e).__name__)
    print(
        f"{time.strftime('%Y-%m-%d %H:%M')} · respuestas: {enviados} enviadas"
    )


if __name__ == "__main__":
    main()
