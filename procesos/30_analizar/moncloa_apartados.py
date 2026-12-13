"""Apartados de las referencias del Consejo de Ministros (2026-12-12).
Trocea fuentes/MONCLOA/referencias/<aaaa>/<fecha>.html (ya archivado) en
apartados: cabecera en mayusculas + cuerpo. Solo lectura local, sin red.
Uso: python3 -I procesos/30_analizar/moncloa_apartados.py <salida.json>
Salida: lista [fecha, cabecera, cuerpo(<=3000)].
"""

import glob
import html
import json
import re
import sys

D0, D1 = "2023-11-17", "2026-10-06"


def main():
    items = []
    for f in sorted(glob.glob("fuentes/MONCLOA/referencias/202[3-6]/*.html")):
        d = f.split("/")[-1][:10]
        if not D0 <= d <= D1:
            continue
        s = open(f, encoding="utf-8", errors="ignore").read()
        t = re.sub(r"(?s)<(script|style)[^>]*>.*?</\1>", "", s)
        t = re.sub(r"<(/p|/h\d|br|/li|/div)[^>]*>", "\n", t)
        t = html.unescape(re.sub(r"<[^>]+>", "", t))
        cur = None
        for ln in (x.strip() for x in t.split("\n")):
            if not ln:
                continue
            if 12 < len(ln) < 300 and ln == ln.upper() and re.search("[A-Z]{4}", ln):
                cur = [d, ln, []]
                items.append(cur)
            elif cur:
                cur[2].append(ln)
    out = [[d, h, " ".join(b)[:3000]] for d, h, b in items if len(" ".join(b)) >= 60]
    json.dump(out, open(sys.argv[1], "w"), ensure_ascii=False)
    print(len(out), "apartados")


if __name__ == "__main__":
    main()
