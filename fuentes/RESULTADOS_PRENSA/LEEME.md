# RESULTADOS_PRENSA

Capturas de resultados de los medios del 29-N (`<medio>/<AAAAMMDDTHHMMSSZ>_<nombre>.gz`, cuerpo original comprimido) y su registro con sha256 en `registro_fuentes.csv`; peticiones y robots en `registro_peticiones.csv` y `_robots/`.

- **RTVE Senado (2026-12-10):** `rtve/*_senado_<circunscripcion>.gz` (60 páginas + `senado_indice`), una pasada con `procesos/30_analizar/senado_rtve_bajar.R` (robots, pausa 3 s, User-Agent del proyecto). Fuente que RTVE cita: Ministerio del Interior. Uso y comprobaciones: `notas/plan_listas.md` (2026-12-10), `regla:senado-prensa-v1`.
- El Mundo: solo para citas (no se usa para datos).
