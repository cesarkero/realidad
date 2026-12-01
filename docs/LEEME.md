# docs/ · documentación del repositorio

- `img/`: imágenes del README. `esquema_procesos.svg` y `esquema_estructura.svg` son **generados**: no se editan a mano. Los escribe `esquemas_generar()` (`R/esquemas.R`) cada día desde el diario, a partir de `procesos/LEEME.md` (etapas, scripts y quién los llama), `modelo/fuentes/carpetas.csv`, `web/_quarto.yml`, `inst/sql/` y `esquemas/carpetas.csv`. Para cambiarlos se cambia esa documentación. Los otros dos diagramas (`flujo_*.svg`) los dibuja `img/diagramas.py`.
- `esquemas/carpetas.csv`: qué es cada carpeta de la raíz (resumen, si se publica, si se dibuja). Una carpeta nueva sin fila sale como aviso.
- `esquemas/oswald_300.woff2` y `oswald_500.woff2`: la letra de la web (Oswald, licencia OFL en `esquemas/OFL.txt`), recortada una sola vez al alfabeto latino, que los esquemas llevan incrustada para verse igual en GitHub. Todo el proceso es R y Graphviz.
- `demo/` (solo local, no se publica): la demo estática antigua (`procesos/40_publicar/demo_construir.sh`, que lee la beta). Para probar la web en local está la minibase (ver el README).
- `TERCEROS.md`: textos completos de las licencias de las bibliotecas, iconos y tipografías de terceros que usa la web (enlazado desde el README).
