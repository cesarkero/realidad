## Privacidad {#privacidad}

Esta web publica datos de personas públicas en su papel público, sacados de fuentes primarias. Aquí se explica qué datos son, de dónde salen, con qué base legal se publican y cómo se corrigen o retiran. Es el aviso para quien aparece sin habernos dado sus datos (art. 14 RGPD; art. 11 LOPDGDD). Si visitas la web: [Privacidad de quien visita](#privacidad-visitas). Si escribes: [Privacidad de quien escribe](#privacidad-propuestas).

**Responsable:** la persona física que figura en el [Aviso legal](aviso-legal.html), a título personal y sin actividad económica. Contacto único: **contacto@realidad.eu**.

### Qué datos y de quién {#privacidad-datos}

| De quién | Qué se publica | De dónde sale |
|---|---|---|
| Diputados, senadores y miembros del Gobierno | Nombre, cargos, partido y grupo, votos y asistencia, intervenciones, declaraciones de actividades y bienes, retribuciones (el neto es una estimación propia, marcada), trayectoria, estudios, obra, año de nacimiento (solo el año), foto oficial o con licencia libre y cuentas públicas que usan en su cargo | Congreso, Senado, La Moncloa, BOE, RUCT, TESEO, BNE; Wikidata y Wikimedia Commons como [referencia](#g-referencia) |
| Cargos públicos con frases atribuidas (DICEN, por persona) | Sus frases literales, con fecha, tipo y enlace a la fuente archivada (sin veredictos de contraste) | Diarios de Sesiones del Congreso y del Senado, La Moncloa, canales propios ([abajo](#privacidad-frases)) |
| Cargos mercantiles de diputados | Nombramientos, reelecciones, ceses y revocaciones como administrador, consejero, presidente, secretario o liquidador de una sociedad, con su fecha y su anuncio | BORME ([abajo](#privacidad-borme)) |
| Candidatos | Nombre, partido, circunscripción y puesto en la lista, desde 1982 | BOE (candidaturas proclamadas), Ministerio del Interior |
| Comparecientes, contertulios, columnistas e invitados | Lo que dicen en una sesión o en antena, o lo que firman, y sus vínculos documentados con cargos o partidos | Diarios de Sesiones, emisiones de radio y TV, prensa, BOE |
| Familiares de personas públicas | Con nombre, solo si tienen vida pública propia; si no, sin nombre («hija», «cónyuge») | Wikidata, con su referencia |
| Perfiles de YouTube y X (SOCIAL-LAB) | Mensajes públicos sobre asuntos públicos y su análisis. Los particulares van con seudónimo; con nombre, solo las cuentas de relevancia pública | API oficiales de YouTube y X |

**Nunca se publican** domicilios, teléfonos, correos, documentos de identidad, datos de salud ni datos de menores. Si aparecen en una fuente, se tapan. Cada dato enlaza a su fuente, con la fecha de captura y la huella sha256 del archivo.

### Base legal {#privacidad-base}

- **Interés legítimo** en informar y permitir el control de la actividad pública (art. 6.1.f RGPD), como ejercicio de la libertad de información (art. 20.1.d de la Constitución; art. 85 RGPD).
- **Afiliación y opinión política** de cargos y candidatos: datos que ellos mismos han hecho manifiestamente públicos al presentarse o al hablar en público (art. 9.2.e RGPD).
- **Documentos oficiales:** se reutilizan citando la fuente y la fecha (Ley 37/2007).
- Puedes **oponerte** a un dato concreto (art. 21 RGPD): se pondera caso a caso.

### Registro Mercantil (BORME) {#privacidad-borme}

- **Qué:** los actos inscritos de un diputado en el órgano de administración de una sociedad (nombramiento, reelección, cese o revocación como administrador, consejero, presidente, secretario o liquidador), con su fecha, BORME, anuncio y enlace al PDF oficial. No se publican los apoderamientos, los socios, los demás administradores, los domicilios ni el capital.
- **De qué sociedades y cuándo:**
  - **Sociedades públicas locales** (comprobadas en el Inventario de Entes del Sector Público Local del Ministerio de Hacienda o con un nombre inequívoco, como «Municipal»): los cargos del mandato, de los dos años anteriores a la primera toma de posesión o posteriores al cese; y los más antiguos, solo si la sociedad consta en ese inventario y el diputado tenía entonces cargo en ese ayuntamiento.
  - **Sociedades privadas:** solo las que el propio diputado declaró al Congreso, y solo los cargos del mandato, de los dos años anteriores o posteriores al cese.
- **Cómo se identifica a la persona:** por una regla pública (`regla:borme-cruce-v6`), sin revisión manual. Exige nombre y apellidos idénticos, la provincia del registro igual a la circunscripción, que la persona estuviera viva y fuera mayor de edad en la fecha del acto, y un documento independiente que lo corrobore: su declaración de actividades, su biografía oficial o su cargo municipal en esas fechas. Por eso va marcado «sin verificar». Su precisión medida está en [Metodología](#metodo-borme).
- **Cómo se describe:** solo el acto («consejero de X, nombramiento, BORME de [fecha]»; «sin cese publicado hasta [fecha de corte]»). Nunca se dice que alguien «es», «sigue» o «no declaró», ni que algo es «incompatible».
- **Fuente:** basado en datos de la Agencia Estatal Boletín Oficial del Estado ([boe.es](https://www.boe.es)). El cruce es propio y no tiene carácter oficial. Estos datos conservan las condiciones de reutilización del BOE.
- **¿No eres tú?** Pulsa «¿Error?» junto al cargo o escribe con el asunto «\[Retirada\] BORME». Se oculta en cuanto llega, mientras se comprueba.

### Frases por persona (DICEN) {#privacidad-frases}

- **Qué:** las frases literales de un cargo público, con su fecha, su tipo (dato, hecho, predicción, propuesta o mensaje) y el enlace a la página archivada del Diario de Sesiones, del documento de La Moncloa o de su canal propio, con la huella sha256. Sin recuentos de aciertos ni veredictos sobre la persona.
- **De quién:** solo de personas con vínculo de diputado, senador o cargo, o con un cargo público en su intervención (`regla:dicho-quien-v1`, `modelo/publicar/dicho_cargos.csv`). No entran los partidos, los comparecientes sin cargo público ni los testigos de comisiones de investigación.
- **Base legal y aviso:** interés legítimo en informar sobre la actividad pública (art. 6.1.f RGPD; art. 20.1.d de la Constitución). La opinión política es la que la persona dijo en sesión pública (art. 9.2.e). Los Diarios de Sesiones se pueden citar y reproducir citando Cámara, página y fecha (arts. 13 y 33.2 de la Ley de Propiedad Intelectual); La Moncloa, citando la fuente (Ley 37/2007; RD 1495/2011). Esta sección es el aviso del art. 14.5.b RGPD: avisar una a una a quien habla en sesión pública exigiría un esfuerzo desproporcionado.
- **Cómo se identifica al orador:** lo nombra la fuente oficial. Cuando La Moncloa solo pone el cargo, se deduce por el cargo que ocupaba ese día y la frase lo dice; puede fallar.
- **Terceros:** se tapan las direcciones con número, los nombres de víctimas de violencia machista y los de particulares sin cargo público que una frase cite con su edad, su residencia o una situación personal (`regla:retirar-nombres-v2`). Se puede escapar alguno: una frase concreta se retira a petición.
- **¿Error o no quieres que salga?** Escribe con el asunto «\[Corrección\]» o «\[Retirada\]»: se oculta en cuanto llega, mientras se comprueba.

### Decisiones automáticas {#privacidad-automaticas}

Las etiquetas automáticas («coincide», «no coincide», «incumple», la nota de SOCIAL-LAB, las identificaciones del BORME) salen de reglas públicas y van marcadas «sin verificar» con su porqué y su fuente. No producen efectos jurídicos sobre nadie (art. 22 RGPD).

### Corregir o retirar un dato {#privacidad-derechos}

- Escribe a **contacto@realidad.eu** con el enlace y el motivo. Asunto: «\[Corrección\]» si el dato es inexacto, «\[Retirada\]» si no debería estar y «\[Privacidad\]» para acceso, rectificación, supresión, oposición o limitación (arts. 15-21 RGPD).
- Es gratis. La respuesta llega en un mes como máximo, ampliable dos meses más con aviso (art. 12.3 RGPD). Solo se piden más datos para identificarte si hay dudas razonables (art. 12.6).
- **Se oculta en cuanto llega**, mientras se revisa: el perfil con seudónimo de un particular y cualquier identificación por nombre que alguien diga que no es suya (BORME, obras, fotos, vínculos).
- **Se mantiene**, aunque se pida su retirada, lo que una persona pública dijo o hizo en su papel público, con su fuente primaria (art. 17.3.a RGPD), salvo que sea inexacto o haya perdido el interés público. Si un dato queda desfasado, se actualiza (art. 86 LOPDGDD).
- Lo retirado no vuelve con la siguiente actualización: se guarda una lista de identificadores, sin nombres, que no se publica.
- Cada corrección queda en el [registro de correcciones](#registro-correcciones), sin datos de quien la pidió.
- Si no estás de acuerdo con la respuesta, puedes reclamar ante la [Agencia Española de Protección de Datos](https://www.aepd.es).

### Cuánto tiempo {#privacidad-plazos}

- **Actividad pública:** se conserva como hemeroteca mientras tenga interés informativo. A petición, se revisa sobre todo lo de quien dejó la vida pública hace tiempo.
- **SOCIAL-LAB:** cuando se detecta que un mensaje se ha borrado en la plataforma, su texto deja de publicarse; solo se cuenta.
- **BORME:** solo se guardan los actos de los diputados que casan con la regla, nunca la tabla completa de nombres del registro.
- **Peticiones de derechos y retiradas:** un registro mínimo, sin el contenido del mensaje, durante 3 años (art. 5.2 RGPD; art. 32 LOPDGDD).

### Quién más interviene {#privacidad-terceros}

- **Red:** la web se sirve desde un equipo propio; Cloudflare gestiona el nombre de dominio y la red (EE. UU.; Marco de Privacidad de Datos UE-EE. UU. y cláusulas tipo).
- **Correo:** mailbox.org (Berlín, dentro de la UE), con contrato de encargo ([Privacidad de quien escribe](#privacidad-propuestas)).
- **Transcripción:** en equipos propios o en servidores de la UE o del Espacio Económico Europeo.
- **Clasificación de textos ya públicos:** con modelos locales y, para una parte, con la API de Anthropic (Anthropic Ireland, Limited, con tratamiento en EE. UU.; garantía: las cláusulas contractuales tipo de la UE incorporadas a su acuerdo de tratamiento de datos). Nunca recibe datos de quien escribe.
- **Reutilización:** los datos propios se pueden reutilizar con licencia CC BY 4.0 ([Licencias](#licencias)). La licencia no cubre la protección de datos: quien los reutilice responde de su uso.
