"""Genera los diagramas del README con el estilo de la web (Oswald, blanco y negro,
sin esquinas redondeadas, acento verde como en el monitor).

Uso:  python3 -I docs/img/diagramas.py <ruta a Oswald[wght].ttf>
La fuente (OFL) se incrusta recortada a los caracteres usados, para que GitHub la
muestre sin pedir nada a terceros. Cada SVG cambia solo a tema oscuro.
2026-11-15, asistente:claude.
"""
import base64
import io
import sys
from pathlib import Path

from fontTools import subset
from fontTools.ttLib import TTFont
from fontTools.varLib import instancer

AQUI = Path(__file__).resolve().parent
W = 1000
COL_W, GAP, X0 = 172, 25, 20
XS = [X0 + i * (COL_W + GAP) for i in range(5)]


def esc(t):
    return t.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def fuente(ttf, peso, texto):
    f = instancer.instantiateVariableFont(TTFont(ttf), {"wght": peso})
    op = subset.Options()
    op.flavor = "woff2"
    op.layout_features = ["kern", "liga"]
    op.name_IDs = ["*"]  # conserva copyright y licencia OFL (nameID 0, 13, 14)
    s = subset.Subsetter(op)
    s.populate(text=texto)
    s.subset(f)
    b = io.BytesIO()
    f.flavor = "woff2"
    f.save(b)
    return base64.b64encode(b.getvalue()).decode()


def estilo(ttf, texto):
    fl, fm = fuente(ttf, 300, texto), fuente(ttf, 500, texto)
    return f"""<style>
@font-face{{font-family:"OswaldR";font-weight:300;src:url(data:font/woff2;base64,{fl}) format("woff2")}}
@font-face{{font-family:"OswaldR";font-weight:500;src:url(data:font/woff2;base64,{fm}) format("woff2")}}
svg{{--bg:#ffffff;--ink:#161616;--sec:#6b6b6b;--line:#e4e4e4;--ok:#2e8b57}}
@media (prefers-color-scheme:dark){{svg{{--bg:#121212;--ink:#ececec;--sec:#9a9a9a;--line:#2a2a2a;--ok:#4cae7c}}}}
text{{font-family:"OswaldR","Oswald","Arial Narrow",sans-serif;font-weight:300;fill:var(--ink)}}
.h{{font-size:23px;font-weight:500}} .hs{{font-size:19px;fill:var(--sec)}}
.k{{font-size:12px;letter-spacing:.14em;fill:var(--sec)}} .n{{font-size:12px;font-weight:500;fill:var(--ok)}}
.t{{font-size:18px;font-weight:500}} .l{{font-size:14px}} .s{{font-size:13px;fill:var(--sec)}} .b{{font-weight:500}}
.fondo{{fill:var(--bg)}} .bar{{fill:var(--ink)}} .gris{{fill:var(--sec)}} .ok{{fill:var(--ok)}} .lin{{fill:var(--line)}}
.fl{{stroke:var(--ink);stroke-width:1.5;fill:none}} .rd{{stroke:var(--sec);stroke-width:1.2;stroke-dasharray:4 3;fill:none}}
.caja{{stroke:var(--ink);stroke-width:1;fill:var(--bg)}} .cajad{{stroke:var(--sec);stroke-width:1;stroke-dasharray:4 3;fill:var(--bg)}}
.pf{{fill:var(--ink)}} .pg{{fill:var(--sec)}}
</style>
<defs>
<marker id="p" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="8" markerHeight="8" orient="auto-start-reverse"><path class="pf" d="M0,0 L8,4 L0,8 z"/></marker>
<marker id="pg" viewBox="0 0 8 8" refX="7" refY="4" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path class="pg" d="M0,0 L8,4 L0,8 z"/></marker>
</defs>"""


def cabecera(titulo, sub):
    return (f'<text x="{X0}" y="40"><tspan class="h">{esc(titulo)}</tspan>'
            f'<tspan class="hs" dx="10">{esc(sub)}</tspan></text>')


def columnas(cols):
    o = []
    for i, (x, (k, t, lineas)) in enumerate(zip(XS, cols)):
        o.append(f'<rect class="bar" x="{x}" y="72" width="{COL_W}" height="4"/>')
        o.append(f'<text x="{x}" y="100"><tspan class="n">{i + 1}</tspan>'
                 f'<tspan class="k" dx="7">{esc(k)}</tspan></text>')
        o.append(f'<text class="t" x="{x}" y="127">{esc(t)}</text>')
        for j, li in enumerate(lineas):
            o.append(f'<text class="l" x="{x}" y="{152 + j * 21}">{esc(li)}</text>')
        if i < 4:
            o.append(f'<line class="fl" x1="{x + COL_W - 2}" y1="121" x2="{x + COL_W + GAP - 9}" '
                     f'y2="121" marker-end="url(#p)"/>')
    return "\n".join(o)


def nota(col, y, alto, lineas, tipo="ok", y0=204):
    """Caja bajo una columna. tipo: ok (barra verde), dash (discontinua), caja."""
    x = XS[col]
    o = []
    conector = "rd" if tipo == "dash" else "fl"
    o.append(f'<line class="{conector}" x1="{x + 14}" y1="{y0}" x2="{x + 14}" y2="{y - 2}"/>')
    cls = "cajad" if tipo == "dash" else "caja"
    o.append(f'<rect class="{cls}" x="{x}" y="{y}" width="{COL_W}" height="{alto}"/>')
    if tipo == "ok":
        o.append(f'<rect class="ok" x="{x}" y="{y}" width="4" height="{alto}"/>')
    for j, (c, li) in enumerate(lineas):
        o.append(f'<text class="{c}" x="{x + 14}" y="{y + 22 + j * 19}">{esc(li)}</text>')
    return "\n".join(o)


def ritmo(y, filas):
    """Filas tipo «cuándo acaba cada trabajo» del monitor: etiqueta, marcas y texto."""
    o = [f'<rect class="lin" x="{X0}" y="{y - 22}" width="{W - 2 * X0}" height="1"/>',
         f'<text class="k" x="{X0}" y="{y}">RITMO</text>']
    for i, (etq, marcas, texto) in enumerate(filas):
        yy = y + 30 + i * 27
        o.append(f'<text class="l b" x="{X0}" y="{yy}">{esc(etq)}</text>')
        o.append(f'<rect class="lin" x="160" y="{yy - 4}" width="380" height="1"/>')
        for (a, b, cls) in marcas:
            o.append(f'<rect class="{cls}" x="{160 + a}" y="{yy - 7}" width="{b}" height="6"/>')
        o.append(f'<text class="s" x="560" y="{yy}">{esc(texto)}</text>')
    return "\n".join(o)


def svg(ttf, alto, titulo, desc, cuerpo):
    import re
    texto = " ".join(re.findall(r">([^<]+)<", cuerpo)) + "0123456789 RITMO"
    texto = texto.replace("&amp;", "&").replace("&lt;", "<").replace("&gt;", ">")
    return (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {alto}" width="{W}" '
            f'height="{alto}" role="img" aria-labelledby="ti de">\n'
            f'<!-- Tipografía: Oswald, © 2016 The Oswald Project Authors, SIL Open Font License 1.1, https://openfontlicense.org -->\n'
            f'<title id="ti">{esc(titulo)}</title><desc id="de">{esc(desc)}</desc>\n'
            f'{estilo(ttf, texto)}\n<rect class="fondo" width="{W}" height="{alto}"/>\n{cuerpo}\n</svg>\n')


def diario(ancho_dia=76, dias=5, off=0, w=10, cls="bar"):
    return [(off + d * ancho_dia, w, cls) for d in range(dias)]


def cebado(ttf):
    cuerpo = "\n".join([
        cabecera("Cebado de la base", "· de la fuente primaria a la web publicada"),
        columnas([
            ("ORIGEN", "Fuentes primarias",
             ["Congreso, Senado, BOE", "radio, TV, pódcast, prensa", "Wikidata, INE, Interior"]),
            ("CAPTURA", "Archivo con sha256",
             ["robots.txt y pausas", "copia íntegra en data-raw/", "si no se puede: «solo a mano»"]),
            ("PROCESO LOCAL", "Transcribir y leer",
             ["Whisper + pyannote, 2 GPU", "OCR de PDF escaneados", "reglas públicas en modelo/"]),
            ("BASE", "SQLite de trabajo",
             ["todo entra como candidata", "historial de cada cambio", "no sale del equipo"]),
            ("PUBLICACIÓN", "Web estática",
             ["vistas v_publico_*", "JSON y Parquet por pestaña", "Quarto, servidor y túnel"]),
        ]),
        nota(2, 230, 62, [("l b", "API, solo para el resto"),
                          ("s", "lo que acierta pasa a ser regla")], "dash"),
        nota(3, 230, 80, [("l b", "Una persona verifica"),
                          ("s", "de candidata a verificada;"),
                          ("s", "lo demás, «sin verificar»")]),
        ritmo(350, [
            ("Cola de medios", [(0, 380, "bar")], "continua · tandas de 200 piezas · exporta cada 15 min"),
            ("Diario", diario(), "AHORA, ratios, presencia y activos"),
            ("Senado", diario(off=40, w=18, cls="gris"), "una vez por noche · 60 s entre peticiones"),
        ]),
    ])
    return svg(ttf, 450, "Cebado de la base de datos",
               "Cinco pasos: fuentes primarias, captura con sha256, proceso local, base SQLite "
               "con todo como candidato y publicación estática; una persona verifica y la API "
               "solo cubre lo que no resuelve lo local.", cuerpo)


def publicacion(ttf):
    cuerpo = "\n".join([
        cabecera("Datos abiertos", "· propuesta: volcado mensual semiautomático"),
        columnas([
            ("BASE", "SQLite de trabajo",
             ["privada, con todo", "audio y fuentes aparte", "nunca se sube"]),
            ("FILTRO", "Solo lo publicable",
             ["vistas v_publico_*", "fuera: particulares y audio", "cada fila con su estado"]),
            ("VOLCADO", "Paquete versionado",
             ["Parquet + SQLite pública", "sha256 y manifiesto", "ficha de datos y cambios"]),
            ("REVISIÓN", "Comprobar y aprobar",
             ["pruebas automáticas", "datos personales y tamaño", "borrador de versión"]),
            ("GITHUB", "Repositorio de datos",
             ["Releases, ≤ 2 GiB por archivo", "CC BY 4.0 (propuesta)", "Sponsor (previsto)"]),
        ]),
        nota(2, 230, 62, [("l b", "Sello de tiempo"),
                          ("s", "OpenTimestamps del manifiesto")], "dash"),
        nota(3, 230, 62, [("l b", "Único paso a mano"),
                          ("s", "un clic: publicar la versión")]),
        nota(4, 230, 62, [("l b", "Zenodo"), ("s", "DOI y copia permanente")], "caja"),
        nota(4, 304, 62, [("l b", "Hugging Face"), ("s", "datos consultables")],
             "caja", y0=292),
        ritmo(420, [
            ("Volcado", diario(ancho_dia=76, dias=5, w=10), "mensual, el día 1 · versión AAAA.MM"),
            ("Esquema", [(150, 10, "gris")], "cambio de estructura · versión mayor con notas"),
            ("Retiradas", [(60, 6, "gris"), (250, 6, "gris")], "rectificación o retirada · versión extra y registro"),
        ]),
    ])
    return svg(ttf, 530, "Propuesta de publicación de datos abiertos",
               "Base privada, filtro de lo publicable, volcado versionado con sha256, revisión "
               "con un único paso a mano y publicación en GitHub Releases, con espejos en Zenodo "
               "y Hugging Face.", cuerpo)


if __name__ == "__main__":
    ttf = sys.argv[1]
    (AQUI / "flujo_cebado.svg").write_text(cebado(ttf), encoding="utf-8")
    (AQUI / "flujo_datos_abiertos.svg").write_text(publicacion(ttf), encoding="utf-8")
    print("ok")
