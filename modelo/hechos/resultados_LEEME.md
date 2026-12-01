# Resultados electorales de la vista RESULTADOS (DICEN · campaña)

Origen único: resultados oficiales del Ministerio del Interior
(https://resultados.infoelectoral.interior.gob.es/). El servidor bloquea al
robot (Cloudflare, «Just a moment»), y no se sortea (2026-11-30): **solo a mano**.
Una persona descarga la tabla oficial, la archiva en `fuentes/INFOELECTORAL/`
(con sha256 y `registro_fuentes.csv`) y vuelca aquí las cifras tal cual.

- `resultados_cabecera.csv`: una fila por convocatoria (`eleccion` = id de
  `mitin_elecciones.csv`, p. ej. `generales-2026`). `estado`: `provisional` o
  `definitivo`; `actualizado`: ISO 8601 UTC de la descarga oficial; `censo`,
  `votantes`, `blancos`, `nulos`: cifras absolutas (la participación y los %
  los calcula `R/resultados.R`); `escanos_total` (350 en el Congreso).
- `resultados_partidos.csv`: una fila por candidatura (`marca` como en
  `modelo/listas/marcas_2026.csv`, para el color).

`resultados_exportar()` genera `web/datos/resultados.json`; hasta la fecha
`resultados_actualizar_fin` de `modelo/calendario.csv` se vuelve a exportar en
cada pasada y el estado sigue «provisional».

## Composición de prensa (2026-11-30, regla:resultados-prensa-v1)

Mientras no haya datos oficiales cargados (ni datos abiertos del Ministerio),
la vista usa la coincidencia de al menos tres medios de grupos editoriales
distintos (`R/resultados_prensa.R`):

- `resultados_prensa_medios.csv`: medios, grupo y dirección de lectura.
- `resultados_prensa_candidaturas.csv`: candidaturas, color e identificadores
  (Interior, Unidad Editorial) y alias por medio.
- `resultados_prensa_circunscripciones.csv`: 52 circunscripciones (INE) y su
  ruta en La Vanguardia.
- `resultados_prensa_reglas.csv`: mínimo de medios, tolerancias y cadencias.

Capturas con sha256 en `fuentes/RESULTADOS_PRENSA/` (solo se archiva lo que
cambia) y estado en `data/resultados_prensa/`. Cuando se cargue
`resultados_cabecera.csv`, esa fuente oficial pasa a ser la vista y la prensa
queda como contraste. `resultados_oficial_vigilar()` avisa (mensaje y
`data/resultados_prensa/aviso_ministerio.json`) si aparecen los datos abiertos.
