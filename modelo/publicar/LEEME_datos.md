# Datos abiertos de realidad.eu

Versión del {{fecha}}. Se regenera cada día: usa siempre la última, enlazada en <https://realidad.eu/about.html#datos-abiertos>.

## Avisos

1. **Fuentes.** Cada fila sale de una fuente primaria: Congreso y Senado (datos abiertos y Diarios de Sesiones), BOE, La Moncloa, Wikidata, Wikimedia Commons, BNE y OpenAlex. Las filas llevan el enlace a su documento (`fuente_url`, `url`, `url_pdf`). Cita la fuente original, no desnaturalices el dato y da su fecha (Ley 37/2007, art. 8; RD 1495/2011).
2. **Licencias.** Lo propio (selección, clasificación, emparejamientos y cifras) va con CC BY 4.0: cita «realidad.eu» y la fecha de esta versión. Lo de terceros conserva su licencia: Wikidata, BNE y OpenAlex, CC0; cada foto, la suya (columnas `licencia` y `condiciones`). Aquí solo hay enlaces a las fotos, no las fotos. Las fotos de Commons se reutilizan según sus [condiciones](https://commons.wikimedia.org/wiki/Commons:Reusing_content_outside_Wikimedia).
3. **Sin verificar.** Todo lo que asigna una regla o un modelo es candidato hasta que lo revise una persona. Es el caso de `obra` (estado «candidata») y de `relaciones` (columna `verificacion`). En `obra` solo van las atribuciones por ORCID o por QID de Wikidata; las emparejadas solo por nombre no se publican aquí.
4. **Datos personales.** Hay datos de personas con cargo público y de comparecientes en las Cortes, ligados a su actividad pública. La licencia no autoriza a tratar datos personales: quien los reutilice necesita su propia base legal (art. 6 RGPD) y debe respetar la minimización y la exactitud. No se publican menores ni particulares sin cargo, ni la fecha de nacimiento completa, el estado civil o el domicilio.
5. **Corrección y retirada.** Escribe a contacto@realidad.eu con el enlace y el motivo, con el asunto «[Corrección]», «[Retirada]» o «[Privacidad]». Se responde en un mes como máximo. Lo corregido o retirado desaparece de la versión siguiente: borra las copias anteriores.
6. **Versión y cambios.** La fecha de esta versión está arriba y en `actualizado.txt`. Los cambios de contenido o de formato, al final de este archivo.

## Archivos

{{archivos}}

Formato Apache Parquet. Los id (`ente_id`, `hablante_id`, `declaracion_id`…) enlazan las tablas entre sí.

## Diccionario de columnas

{{diccionario}}

## Cambios

{{cambios}}
