# Acerca de este proyecto

## Qué se busca {#que-se-busca}

Un centralizador público, trazable y autoactualizable de **fuentes primarias** sobre lo que dicen y hacen personajes públicos, entidades, empresas y partidos políticos, junto a herramientas didácticas de análisis estadístico.

Tiene seis pestañas, pensadas para leerse en este orden:

1. **AHORA**: quién está en las noticias y por qué. Las personas más nombradas en los titulares de los últimos días, los términos que más destacan y, para cada una, primero lo que ha dicho ella misma en fuentes primarias y después los titulares literales que la nombran.
2. **DICEN**: lo que se dice en entrevistas, programas, ruedas de prensa, debates y mítines, transcrito minuto a minuto, con cada afirmación y su contraste con fuentes oficiales.
3. **HACEN**: lo que hace cada persona: cargos, votos, candidaturas y compromisos, y lo que dijo contrastado con los hechos, con las fuentes primarias lado a lado.
4. **OPINAN**: quién firma opinión y de quién escribe. Columnas y tribunas de las secciones de opinión de 18 medios de todo el espectro, con firma, fecha y enlace al original.
5. **METAPOLÍTICA**: la política medida de otras formas: cómo cambian los diputados desde 1977 (Ratios), contertulios con vínculo documentado (Activos), parentescos, ausencia en las votaciones, cooperación internacional y lo que cobra cada diputado.
6. **SOCIAL-LAB**: cómo participan las cuentas de YouTube y X en la conversación (dónde, con quién y con qué tono) y qué se dice de una persona, un partido o un tema. No da probabilidades de bot; la guía para reconocer señales de automatización es la [Nota 05 del cuaderno metodológico](nota-05-bots.qmd).

### Principios

- **Solo fuentes primarias.** Lo dicho se documenta con el clip, documento o publicación original, con marca de tiempo.
- **Los modelos solo hacen trabajo técnico**: transcribir, separar voces, localizar fuentes y proponer candidatos. Lo que propone un modelo, local (qwen3:8b) o de la API de Anthropic (solo con datos ya públicos), va firmado con su nombre y marcado «sin verificar» hasta que una persona lo comprueba contra el original. Ningún veredicto lo da un modelo sin decirlo. Detalle en [Herramientas y equipos](#herramientas).
- **Copia de respaldo** de toda fuente detectada, para protegerse de borrados.
- **Trazabilidad completa**: cada registro guarda de dónde viene, cuándo se capturó, quién lo verificó y por qué vía se descubrió.
- **Cada cita con su contexto y su nivel.** Junto a cada fragmento se muestra, en gris, el texto que lo rodea en la misma intervención. «Revisada» significa que una persona comprobó el fragmento y su contexto. «Literal comprobado» significa que la máquina comprobó que el texto, el hablante y el documento coinciden con el Diario de Sesiones y que pasa reglas públicas de contexto (no es cita de otra persona, ni pregunta, ni hipótesis, ni va seguido de risas o de una réplica). Una muestra al azar de las automáticas se revisa a mano; si se retiran demasiadas, la verificación automática se suspende.
- **Lenguaje neutro**: se muestra una «contradicción documentada», no se califica a nadie de «mentiroso». Quien lo consulta juzga.
- **Siempre en relativo.** Toda cifra absoluta o sumada se da también en euros constantes, por habitante o por persona en necesidad, como % del PIB o del presupuesto y por año y legislatura ([método](#metodo-relativo)).
- **Lo oficial y la referencia, separados.** La ficha de cada persona combina datos oficiales (Congreso, Senado, BOE) con datos de [referencia](#g-referencia) de Wikidata: foto, enlaces a perfiles públicos, fecha de nacimiento, empleadores y estudios. Lo de Wikidata va siempre marcado, enlazado a su elemento y con el número de referencias que cita, y solo aparece si el elemento casa con la persona por una regla fija (fecha de nacimiento oficial, o nombre y legislaturas).
- **Fotos con autoría.** Primero, la de Wikimedia Commons con licencia libre que enlaza Wikidata; si no hay, la oficial (Congreso, Senado o La Moncloa). A color, en un marco circular que no altera el archivo; al pulsarla, autor, licencia o fecha de actualización y enlace al original. Se guarda copia de respaldo.
- **Redes y webs, por sus vías públicas.** De LinkedIn (prohíbe la extracción automática) y las webs personales solo se pone el enlace. Las redes y las webs institucionales y de partido se leen solo por sus API oficiales, sus feeds o las páginas que su `robots.txt` permite.

---

## Orígenes y proyectos relacionados {#origenes}

Las fuentes primarias que se usan, con su URL, archivos y sha256, están en [Fuentes](fuentes.qmd). Aquí, los proyectos que llevan a ellas o sirven de método:

- **descubridor**: proyectos que ya enlazan a fuentes primarias, como verificadores y agregadores de noticias. **No se copia su contenido ni su veredicto.** Se sigue el enlace hasta la fuente primaria, se archiva esa fuente y en el registro se anota qué origen la descubrió.
- **referencia**: proyectos, artículos y herramientas que sirven como método o contexto. Ninguno cubre por completo lo que se busca aquí, sobre todo en español.
- **respaldo**: archivos de terceros donde se guarda copia independiente.

*Comprobado* indica la fecha de la última comprobación online del estado del origen. La lista se mantiene en `modelo/origenes/origenes.csv`, versionada en git.
