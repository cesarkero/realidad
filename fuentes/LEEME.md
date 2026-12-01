<!-- Generado por fuentes_leeme() desde modelo/fuentes/carpetas.csv. No editar a mano. -->

# fuentes/ (antes data-raw/)

Solo datos: las fuentes primarias archivadas, con sus registros y marcadores. El código que las llena está en `R/` y `procesos/`. Cada carpeta tiene su `LEEME.md` con qué es, de dónde viene, qué código la llena o la lee y su estado.

- `data-raw` es un enlace de compatibilidad, porque el historial guarda rutas antiguas.
- Para añadir o cambiar una carpeta se edita `modelo/fuentes/carpetas.csv` y se ejecuta `fuentes_leeme()`; el diario lo hace solo y avisa de las carpetas sin ficha.
- Los orígenes (URL, acceso, condiciones de uso) están en `modelo/origenes/origenes.csv`.
- Lo que no es fuente (registros, resultados intermedios, colas, lo archivado) vive en `data/` (ver `data/LEEME.md`).
- **Estado:** `vivo` (se actualiza solo), `a mano` o `cerrado`.

## Fuente primaria

| Carpeta | Qué es | Estado |
|---|---|---|
| [ACERVO](ACERVO/LEEME.md) | Documentos de los organismos que se citan en DICEN (informes, estadísticas, notas), uno por organismo, para el contraste de cifras | vivo |
| [BOE](BOE/LEEME.md) | Sumarios y disposiciones del BOE: nombramientos, listas electorales, retribuciones y sumarios históricos de 1977 a 2008 | vivo |
| [BORME](BORME/LEEME.md) | Sumarios y PDF del BORME, sección A (actos inscritos), por provincia | a mano |
| [BUZON](BUZON/LEEME.md) | Entrada de lo que solo se puede descargar a mano en un navegador (retos anti-robot), con su manifiesto sha256 | a mano |
| [CASAREAL](CASAREAL/LEEME.md) | Discursos oficiales de la Casa del Rey (texto íntegro) | vivo |
| [CIS](CIS/LEEME.md) | Centro de Investigaciones Sociológicas: microdatos, ficha técnica, cuestionario y estimación de cada estudio (por ahora, el 3584, preelectoral de las generales de 2026), con su manifiesto sha256, para ENCUESTAS | a mano |
| [CONGRESO](CONGRESO/LEEME.md) | Diputados, intervenciones, votaciones nominales, Diarios de Sesiones y declaraciones de intereses del Congreso | vivo |
| [COOPERACION](COOPERACION/LEEME.md) | Ayudas y subvenciones de cooperación internacional: BDNS, BOE, Cooperación Española y OCDE (CRS) | vivo |
| [EMISORES](EMISORES/LEEME.md) | Mensajes de Telegram y Bluesky de los emisores oficiales de mítines | vivo |
| [ESTUDIOS](ESTUDIOS/LEEME.md) | Estudios y centros educativos de cada persona, del extracto local de Wikidata y de los registros de centros | vivo |
| [FALSEDADES](FALSEDADES/LEEME.md) | Páginas archivadas que documentan afirmaciones falsas de una persona | a mano |
| [FUENTES](FUENTES/LEEME.md) | Webs oficiales por persona (parlamentos, diputaciones, ayuntamientos, partidos) y el registro de cada petición | vivo |
| [HACIENDA](HACIENDA/LEEME.md) | Documentos de Hacienda bajados a mano (su web no admite robots) | a mano |
| [INFOELECTORAL](INFOELECTORAL/LEEME.md) | Resultados electorales oficiales del Ministerio del Interior: copias de Wayback y, a mano, electos con nombre: municipales, Congreso 1977-79, Senado, cabildos y Parlamento Europeo | a mano |
| [LOCAL](LOCAL/LEEME.md) | Datos municipales bajados a mano (SEPE, Seguridad Social) porque sus servidores vetan a los robots | a mano |
| [MEDIOS](MEDIOS/LEEME.md) | Audio, transcripciones, subtítulos, listados de episodios y cortes de radio, televisión, podcasts y YouTube, una carpeta por programa o canal | vivo |
| [MONCLOA](MONCLOA/LEEME.md) | Referencias del Consejo de Ministros, biografías, fotos y audio de La Moncloa | vivo |
| [OBRA](OBRA/LEEME.md) | Obra publicada por cada persona: Biblioteca Nacional, OpenAlex, prensa y Wikidata | vivo |
| [PARENTESCOS](PARENTESCOS/LEEME.md) | Participaciones significativas declaradas en la CNMV y listas de empresarios, nobles y sindicalistas para Parentescos | a mano |
| [PARLAMENTO_EUROPEO](PARLAMENTO_EUROPEO/LEEME.md) | Eurodiputados españoles: API del Parlamento Europeo, declaraciones y proclamación en el BOE | a mano |
| [PARTIDOS](PARTIDOS/LEEME.md) | Webs y agendas oficiales de los partidos, una carpeta por partido | vivo |
| [PERFIL_MEDIATICO](PERFIL_MEDIATICO/LEEME.md) | Perfiles de personas con presencia en medios: Bluesky, altos cargos del BOE y censo de Wikidata | a mano |
| [POBLACION](POBLACION/LEEME.md) | Series de población del INE (EPA y ECP) para la población de referencia de RATIOS | vivo |
| [PROGRAMAS](PROGRAMAS/LEEME.md) | Programas electorales de todas las convocatorias, en PDF y texto, por legislatura | vivo |
| [RATIOS](RATIOS/LEEME.md) | Cargos y estudios del extracto local de Wikidata para las ratios de METAPOLÍTICA | vivo |
| [REDES](REDES/LEEME.md) | Publicaciones y respuestas en Bluesky, X y YouTube, una carpeta por cuenta | vivo |
| [SECTOR](SECTOR/LEEME.md) | Universidades y sus alias en Wikidata | a mano |
| [SENADO](SENADO/LEEME.md) | Senadores, Diarios de Sesiones y su carga; registro de la recogida nocturna | vivo |
| [TERTULIAS](TERTULIAS/LEEME.md) | Contertulios con su ficha en el extracto local de Wikidata | vivo |
| [TITULOS](TITULOS/LEEME.md) | Títulos académicos oficiales: RUCT, TESEO y BOE, para contrastar lo declarado | vivo |
| [VERIFICADORES](VERIFICADORES/LEEME.md) | Índice de las piezas de los verificadores (EFE, Maldita, Newtral, Verificat) como pista hacia la fuente original | vivo |
| [VINCULOS](VINCULOS/LEEME.md) | Vínculos documentados con partidos y gobiernos: BOE, BOA, INE y Wikidata | vivo |
| [WEB_PROPIA](WEB_PROPIA/LEEME.md) | Webs propias (Wikidata P856) de perfiles mediáticos; piloto de 50 webs cerrado sin resultados | cerrado |
| [WEB_TERCEROS](WEB_TERCEROS/LEEME.md) | Páginas de terceros descargadas como prueba de una cita | a mano |
| [WIKIDATA](WIKIDATA/LEEME.md) | Volcado y extracto local de Wikidata (sin SPARQL ni API), páginas de Commons y fichas | vivo |
| [XUNTA](XUNTA/LEEME.md) | Biografías oficiales de la Xunta de Galicia (presidentes y conselleiros), para la trayectoria autonómica | a mano |

## Conjunto de referencia (de terceros)

| Carpeta | Qué es | Estado |
|---|---|---|
| [BOTLAB](BOTLAB/LEEME.md) | Conjuntos externos para SOCIAL-LAB: Cresci-2017 (cuentas etiquetadas), léxico HurtLex y pruebas de clasificación | a mano |
| [MAPA](MAPA/LEEME.md) | Geometrías de España (es-atlas) para los mapas de la web | a mano |
| [MODELOS](MODELOS/LEEME.md) | Modelos descargados de transcripción (Whisper) y voces (pyannote) | a mano |

Las carpetas de propuestas (`PETICIONES/`) y todo lo privado viven fuera del repositorio, en `$REALIDAD_PRIVADO`.
