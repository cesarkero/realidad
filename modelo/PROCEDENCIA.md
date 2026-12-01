# Procedencia y licencia de `modelo/`

`modelo/` reúne las reglas públicas y editables con las que el proyecto clasifica sin IA: patrones, léxicos, tablas de equivalencias y muestras etiquetadas. Esta nota dice qué es propio y qué se deriva de terceros, y con qué licencia se reutiliza cada cosa.

## Licencia

- **Lo propio** (reglas, léxicos, patrones, etiquetas, guías y notas de método): [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/deed.es), atribución «realidad.eu». La licencia cubre también el derecho *sui generis* sobre las tablas (arts. 133-137 LPI).
- **Lo derivado de terceros** conserva su licencia o régimen, que se indica abajo. La CC BY 4.0 no lo sustituye.
- **Protección de datos:** ninguna licencia cubre el tratamiento de datos personales. Quien reutilice nombres de personas debe tener su propia base legal (RGPD).

## Qué se deriva de quién

| Origen | Régimen | Dónde se usa |
|---|---|---|
| **Boletines y organismos públicos españoles**: BOE, Congreso, Senado, parlamentos autonómicos, INE, Seguridad Social, SEPE, Agencia Tributaria, Banco de España, AIReF, Ministerio del Interior, Red Eléctrica, ICANE, Idescat, portales de transparencia autonómicos | Reutilización de la información del sector público (Ley 37/2007 y RD 1495/2011): se permite con cita de la fuente, sin alterar el sentido y con la fecha de actualización. Las normas del BOE no tienen derechos de autor (art. 13 LPI) | `contraste/`, `fuentes/`, `acervo/`, `cooperacion/`, `retribuciones/`, `legislaturas/`, `autonomias/`, `presencia/`, `verdad/` (enlaces a fichas oficiales), `listas/`, `titulos/` |
| **Unión Europea**: Eurostat, Parlamento Europeo | Reutilización con cita (Decisión 2011/833/UE) | `contraste/`, `fuentes/`, `retribuciones/` |
| **Wikidata** (identificadores `Q…`, clases y propiedades) | CC0 1.0 (dominio público) | `ratios/`, `trayectoria/`, `parentescos/`, `medios/`, `verdad/`, `botlab/`, `red/`, `tertulias/` |
| **Wikimedia Commons** (logos) | La de cada archivo; ver `medios/logos.csv`, `cooperacion/logos.csv` y `web/img/coop/CREDITOS.md` | Logos de medios y de entidades de cooperación |
| **Programas electorales y webs de partidos** | Obras de sus autores. Aquí solo hay enlaces y **frases sueltas** citadas para analizarlas (derecho de cita, art. 32.1 LPI), con el identificador del programa de origen | `programas/` (inventario y enlaces), `promesas/*muestra*.csv` (frases etiquetadas para medir el acierto de las reglas) |
| **Medios de comunicación** (canales, programas, feeds, sitemaps) | Solo nombres, enlaces y metadatos públicos para localizar emisiones y artículos; ningún contenido. Los medios que reservan el análisis automático figuran en `medios/tdm.csv` y no se transcriben | `medios/`, `obra/`, `prensa/`, `tertulias/` |
| **Proyecto HODIO (OBERAXE)** y literatura académica | Referencia de método; no se copian sus léxicos ni datos | `botlab/`, `origenes/` |
| **Publicaciones de cargos públicos en redes** | Enlace y resumen propio de lo que dicen, para cruzarlo con fuentes oficiales; señalamientos de terceros, no hechos | `cooperacion/senalamientos.csv` |
| **Directorios autonómicos de centros docentes** (Andalucía, Cataluña, Canarias, Illes Balears, Navarra y Galicia) | La licencia de cada portal (leída el 21-11-2026): Andalucía y Navarra, CC BY 4.0; Galicia, CC BY-SA 4.0 (compartir igual: el extracto de Galicia conserva esa licencia); Canarias, aviso legal del Gobierno de Canarias; Cataluña, «See Terms of Use» en los metadatos del conjunto, que remiten a la Llicència oberta d'ús d'informació – Catalunya (reutilización con cita «Generalitat de Catalunya. Departament d'Educació i Formació Professional»; leída el 25-11-2026); Illes Balears, Creative Commons Attribution (CC BY, ficha del catálogo de datos abiertos de la CAIB, autor «Govern Balear»; leída el 25-11-2026). Solo nombre, municipio, provincia y titularidad, con el enlace a cada conjunto en la columna `url`. La clase `privada_religiosa` es propia (`verdad/estudios_titularidad.csv`) | `verdad/centros_catalogo.csv` (lo genera `procesos/10_recoger/estudios_catalogo.py`) |
| **Centro de Investigaciones Sociológicas (CIS)**, estudio 3584 (preelectoral de las generales del 29-N de 2026), y resultados oficiales y escaños por circunscripción (Junta Electoral Central, BOE) | Condiciones generales de reutilización del sector público estatal (Ley 37/2007, RD 1495/2011), leídas el 01-12-2026 (https://www.cis.es/es/condiciones-reutilizaci%C3%B3n-datos-del-cis): uso libre, también en bruto, citando «Origen de los datos: Centro de Investigaciones Sociológicas», con la fecha de actualización y sin sugerir que el CIS participa o respalda | `encuestas/` |
| **OCDE**: estadísticas del CAD (DAC1, DAC2a, DAC5, DAC7B) y Creditor Reporting System (CRS), donante España | Condiciones de uso de datos de la OCDE (https://www.oecd.org/en/about/terms-conditions.html, apartado «Data», leídas a mano el 01-12-2026): uso libre, también comercial, citando «OECD (año), conjunto, URL o DOI (consultado el …)»; quien reutilice lo derivado debe mantener esa misma cita. Aquí solo hay totales anuales propios calculados sobre la descarga | `cooperacion/crs_resumen.csv` |
| **IATI** (fichero de actividades de la AECID enlazado desde el registro IATI) | Open Data Commons Attribution 1.0 (ODC-BY 1.0; registro IATI de los tres conjuntos de la AECID, consultado el 01-12-2026), además de la Ley 37/2007. Aquí solo hay asignaciones y resúmenes propios | `cooperacion/` (asignación de país, sector y entidad) |
| **Chapel Hill Expert Survey (CHES) 2024** | Sin licencia explícita (leídos chesdata.eu, su GitHub y el codebook el 01-12-2026); se usa con la cita que piden: Rovny et al. (2025), *Electoral Studies* 97, 102981, doi:10.1016/j.electstud.2025.102981. Fuera de la CC BY del proyecto; aquí solo la posición izquierda-derecha (`lrgen`) de 14 partidos y el orden que se deriva | `hechos/resultados_hemiciclo_orden.csv` |
| **ICANE** (Instituto Cántabro de Estadística), serie del valor tasado de la vivienda libre del Ministerio de Vivienda | Reutilización con cita de la fuente y la fecha (Ley 37/2007); los contenidos del portal, CC BY 3.0 ES. Cada fila lleva la URL y el sha256 de la descarga | `cooperacion/precio_vivienda.csv` |

## Lo que no está aquí

- La base de datos, los datos exportados, las fuentes archivadas, las transcripciones y los perfiles no forman parte del repositorio. Sí están las tablas de referencia de esta carpeta, con la procedencia que se indica arriba.
- Las tablas con datos de particulares (`botlab/interes.txt`, `botlab/apodos.csv`, `botlab/videos_fuera.csv`, `botlab/cuentas_publicas_local.csv`) y las listas de retiradas (`parentescos/retirados.csv`; las cuentas retiradas de SOCIAL-LAB viven en la carpeta privada) se quedan fuera.
- También quedan fuera las plantillas de correo (`correo/`), los costes propios del proyecto (`costes/`), el rastreo de medios (`medios/rastreo/`) y las propuestas de visitantes (`peticiones/`).

## Cómo corregir

Si algo de esta carpeta procede de una fuente que no figura aquí, o su licencia no permite este uso, escribe a `contacto@realidad.eu` y se retira o se corrige.
