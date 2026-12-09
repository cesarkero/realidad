## Datos abiertos {#datos-abiertos}

Versión del 2026-12-09, regenerada cada día. Formato Parquet. Avisos, licencias y diccionario de columnas: [LEEME](datos/LEEME_datos.md).

| Archivo | Qué es | Tamaño | Licencia |
|---|---|---:|---|
| [declaraciones](datos/declaraciones.parquet) | Fragmentos literales de una intervención, con su contexto y su fuente | 174 KB | Ley 37/2007 · art. 32 LPI |
| [relaciones](datos/relaciones.parquet) | Contraste entre una declaración y un hecho oficial; automático y sin verificar salvo que diga lo contrario | 11 KB | CC BY 4.0 |
| [entes](datos/entes.parquet) | Personas y organizaciones que aparecen en algún archivo: id, nombre y QID de Wikidata | 195 KB | CC BY 4.0 · Wikidata CC0 |
| [vinculos](datos/vinculos.parquet) | Cargos, escaños, grupos parlamentarios y candidaturas por las que salió elegido/a | 184 KB | Ley 37/2007 · CC BY 4.0 lo propio |
| [intervenciones](datos/intervenciones.parquet) | Intervenciones en las Cortes: quién, cuándo, órgano, cargo, asunto, vídeo y página del Diario (sin texto) | 9,5 MB | Ley 37/2007 · CC BY 4.0 lo propio |
| [trayectoria](datos/trayectoria.parquet) | Entradas de la biografía oficial, literales y clasificadas por ámbito (sin datos personales) | 581 KB | Ley 37/2007 · CC BY 4.0 la clasificación |
| [imagenes](datos/imagenes.parquet) | Enlace a la foto de Wikimedia Commons con autor y licencia | 184 KB | La de cada foto (columna licencia) |
| [fotos_oficiales](datos/fotos_oficiales.parquet) | Enlace a la foto oficial con autor y condiciones (la foto no se redistribuye aquí) | 371 KB | Condiciones de cada fuente (columna condiciones) |
| [enlaces](datos/enlaces.parquet) | Web y perfiles públicos en redes; Facebook, Instagram y LinkedIn solo con cargo vigente | 49 KB | CC0 |
| [wd_trayectoria](datos/wd_trayectoria.parquet) | Cargos, ocupaciones, empleadores y estudios según Wikidata, con sus referencias | 212 KB | CC0 |
| [wd_datos](datos/wd_datos.parquet) | Año de nacimiento, fecha de defunción y ORCID | 85 KB | CC0 |
| [votaciones](datos/votaciones.parquet) | Votaciones nominales del Congreso: asunto, resultado y enlace | 1,2 MB | Ley 37/2007 · CC BY 4.0 lo propio |
| [votos](datos/votos.parquet) | Voto de cada diputado en cada votación y la posición mayoritaria de su grupo | 6,2 MB | Ley 37/2007 · CC BY 4.0 lo propio |
| [obra](datos/obra.parquet) | Libros y artículos atribuidos por ORCID o QID; candidatos, sin verificar | 417 KB | CC0 · CC BY 4.0 el emparejamiento |
| [medios_activos](datos/medios_activos.parquet) | Piezas de medios que nombran a los activos de HACEN: título, medio, fecha y enlace | 13 KB | Metadatos · CC BY 4.0 |

La licencia no autoriza a tratar datos personales. Para corregir o retirar un dato: [Correcciones y retiradas](#correcciones); lo corregido desaparece de la versión siguiente.
