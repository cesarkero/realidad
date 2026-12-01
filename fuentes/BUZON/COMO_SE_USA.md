# Buzón de descarga asistida (vía B)

Para lo que solo se abre en un navegador (retos Cloudflare, etc.). Autoría: asistente:claude, 2026-11-10.

## Cómo se usa
1. Abre el enlace en tu navegador, como cualquier persona, y descarga el fichero. Nada de automatizar el navegador.
2. Déjalo en `fuentes/BUZON/<fuente>/` (por ejemplo `INFOELECTORAL/`).
3. Opcional: al lado, un `<fichero>.url` de una línea con la URL de origen.
4. Ejecuta `Rscript -e 'devtools::load_all(); manifiesto_sha256("fuentes/BUZON/<fuente>")'`. Escribe `manifiesto_sha256.json` en la carpeta con ruta, bytes, fecha y sha256 de cada fichero. (Hasta el 2026-11-24 lo hacía `buzon_registrar.py`, ya archivado, que escribía `MANIFIESTO.csv`.)
5. El dueño de cada espacio (`listas`, `contraste`…) carga el fichero y registra la `fuente` con ese sha256. El script no toca la base.

Las carpetas con descarga automática por API oficial (por ejemplo `PE_ESTATUTO/`) llevan su propio manifiesto con el origen «descarga automática».

## Carpetas
- `INFOELECTORAL/`: ver `INFOELECTORAL/ENLACES.md`.
- `PE_ESTATUTO/`: Estatuto de eurodiputados, Reglamento 2016/300 y Estatuto de los Funcionarios (Cellar, ya descargado).
