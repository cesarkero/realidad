# Reglas públicas de RATIOS (METAPOLÍTICA)

Listas y escalas fijas que usa `metapolitica_exportar()` (R/metapolitica.R). Se editan a mano; cada fila dice su fuente.

- `parlamentos_autonomicos.csv`: cargos de Wikidata (P39) que son escaño en un parlamento autonómico.
- `formacion_escala.csv`: escala de formación acumulada (todos los títulos, no solo el más alto).
- `centros.csv`: centros de estudio de Wikidata (P69) con etapa y titularidad. `autoria` dice de dónde sale: `regla:centros-wikidata-v1` (clase P31 de Wikidata o `modelo/trayectoria/universidades.csv`) o `asistente:claude` (propuesta). **Una propuesta no cuenta hasta que alguien rellene `verificado_por`.**
- `poblacion_estudios.csv`: correspondencia de las categorías de la EPA, Eurostat y los censos (1981, 1991, 2021-) con la escala 1-5. Regla `regla:poblacion-censo-cercano-v1` (en `R/poblacion_ratios.R`): una legislatura anterior a 1992 sin censo en su periodo toma el censo (1981 o 1991) más cercano al año central de la legislatura, sin interpolar, y se marca `aproximado`.
