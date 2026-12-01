# about/ · textos de «Acerca de»

Trozos en Markdown que incluye `web/about.qmd`. Tres son generados y no se editan a mano:
- `glosario.md`: sale de `modelo/glosario/terminos.csv` (`procesos/40_publicar/glosario_generar.R`).
- `correcciones.md`: sale de `modelo/correcciones/correcciones.csv` (`procesos/40_publicar/correcciones_generar.R`).
- `datos_abiertos.md`: lo escribe `exportar_publico()` (`R/datos_abiertos.R`) con los archivos, tamaños y licencias del día; metadatos en `modelo/publicar/`.
