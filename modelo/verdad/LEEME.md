# Activos (HACEN)

Personas sin cargo público con gran altavoz o que forman parte de grupos de presión reconocidos y con actividad. Se ven en HACEN al elegir «Activos» en el desplegable; la ficha al azar de entrada sigue siendo solo de políticos en activo.

- `activos.csv`: una fila por persona. `motivo` dice por qué entra; `grupo` y `fuente_url`, el grupo de presión u organización y el documento que lo acredita, si lo hay. `anadido_por`: quién la propone (usuario o asistente:claude, que no cuenta como verificado).
- `activos_cargar()` (R/activos.R) da de alta a quien falte y la exportación lo marca en `personas.json` (`activo`).

## Estudios (HACEN)
- `centros_catalogo.csv`: centros no universitarios de las comunidades con directorio abierto (Cataluña, Andalucía, Galicia, Navarra, Baleares, Canarias) con titularidad pública / concertada / privada / privada_religiosa. Se regenera con `python3 -I procesos/10_recoger/estudios_catalogo.py` (entrada en `fuentes/ESTUDIOS/centros_ccaa/`). Un nombre solo casa con una persona si el municipio aparece en su texto.
- `estudios_etapa_centro.csv`: corrige la etapa por el nombre del centro (un «colegio» o «escuela» que es de posgrado).
- `estudios_*.csv`: etapa, titularidad, clases de Wikidata y alias (ver cabecera de `R/estudios.R`). Ratios: `estudios_ratios()` → `web/datos/ratios_ensenanza.json`.
