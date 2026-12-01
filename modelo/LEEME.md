# modelo/

Todo lo que el proyecto decide **sin IA** vive aquí, en CSV y TXT que cualquiera puede leer y proponer cambiar (ver `.github/CONTRIBUTING.md`). La procedencia y la licencia de lo que viene de terceros están en `PROCEDENCIA.md`.

Cada archivo es de uno de estos tres tipos:

- **Regla:** decide algo (clasifica, excluye, contrasta). Cambiarla cambia resultados; lleva versión (`regla:<nombre>-vN`).
- **Configuración:** catálogos y parámetros (qué fuentes se leen, fechas de corte, alias). Cambiarla cambia qué se recoge o cómo se muestra.
- **Derivado:** tabla generada por un script a partir de fuentes públicas; no se edita a mano, se regenera.

| Carpeta | Tipo | Qué hay |
|---|---|---|
| `afirmaciones/` | regla | Tipo de afirmación (dato, predicción, mensaje político), triaje, no comprobable, relativizar |
| `hechos/` | regla | Publicidad, desconexiones, oyentes, presentadores, mítines (lugares, partidos, mensajes) |
| `contraste/` | regla | Tolerancias, series oficiales por indicador, periodos, referencias y votaciones para contrastar cifras |
| `promesas/`, `programas/`, `compromisos/` | regla | Qué se puede medir de una promesa o un programa y cómo se resuelve; inventario de programas (configuración) |
| `botlab/` | regla | Léxicos y parámetros del SOCIESCORE (tono, lenguaje, datos personales); canales y cuentas públicas (configuración) |
| `trayectoria/`, `titulos/` | regla | Clasificación de biografías oficiales (formación, sector, idiomas, cuerpos) |
| `verdad/` | regla y derivado | Estudios y titularidad (regla); `centros_catalogo.csv` (derivado, `R/estudios_catalogo.R`) |
| `parentescos/`, `metapolitica/`, `ratios/` | regla | Familias, empresas, fichajes y escalas para METAPOLÍTICA |
| `borme/` | regla | `nombres_equivalentes.csv`: nombre en otra lengua = mismo nombre (Joan-Juan, Josep-José…), para el cruce BORME x diputados (`regla:borme-cruce-v4`); columnas `canonica,variante` sin tildes y en mayúsculas; no vale para nombres distintos («María Vanessa» no es «María Isabel»); `empresa_publica_patrones.csv`: patrones inequívocos de empresa pública en el nombre de la sociedad (nunca «Mixta» ni «Aguas de»); `retirados.csv`: filas o personas retiradas de lo publicable (`borme_id`, `ente_id`, `fecha`, `motivo`) |
| `presencia/` | regla | Temas CAP agrupados en bloques |
| `tertulias/`, `opinion/` | regla | Identidad de contertulios y firmas (alias, exclusiones) |
| `red/` | regla | Clases y conceptos para «quién dijo qué de qué» |
| `transcripcion/` | regla y configuración | Correcciones de oído, idioma por canal, modelos de transcripción |
| `hoy/` | regla | Familias de palabras e hitos de AHORA; `pieza_completa.csv` (`anuncio_id,completa_id,motivo,autor`): anuncio corto de un acto → grabación completa; AHORA enlaza a la ficha de DICEN de la completa cuando existe |
| `cooperacion/` | configuración y derivado | Entidades, sectores y fuentes (configuración); `crs_resumen.csv`, `paci_resumen.csv`, `ejecucion*.csv` (derivados de OCDE, PACI e IATI) |
| `retribuciones/` | configuración | Retribuciones oficiales de cargos, con su fuente |
| `medios/`, `prensa/`, `obra/` | configuración | Catálogo de medios, canales, feeds y sitemaps; reserva de minería de textos (`tdm.csv`, regla); qué canales van primero o no se mandan a la transcripción en la nube (`nube.csv`) |
| `fuentes/`, `acervo/`, `origenes/` | configuración | Fuentes primarias por persona, organismos y catálogo de orígenes |
| `legislaturas/`, `autonomias/`, `partidos/`, `listas/` | configuración | Elecciones, disoluciones, parlamentos, webs de partido y marcas electorales |
| `glosario/`, `correcciones/`, `progreso/`, `verificacion/` | configuración | Glosario público, registro de correcciones, hitos y contexto de verificación |
| `publicar/` | regla y configuración | Datos abiertos (`exportar_publico()`, revisión jurídica 18): `hablantes_excluidos.csv` (cargos que no se publican: posibles menores y particulares, `regla:hablantes-excluidos-v1`; también los aplican AHORA, DICEN y METAPOLÍTICA), `trayectoria_excluir.csv` (`regla:trayectoria-personal-v2`, con `salvo`), `retiradas.csv` (`tabla,columna,valor,motivo,fecha,autor`; las de personas, en la carpeta privada), `archivos.csv`, `diccionario.csv`, `cambios.csv` y la plantilla `LEEME_datos.md` |
| `monitor/` | configuración | Eventos y reglas de vigilancia de los procesos locales |
| `calendario.csv` | configuración | Fechas de corte (cola, emisores, campaña); prorrogar es editar una celda |

Algunos CSV empiezan con líneas `#` que explican su autoría y su criterio. Las pruebas (`tests/testthat/test-modelo.R`) comprueban que todos se leen y tienen cabecera.
