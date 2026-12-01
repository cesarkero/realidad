# realidad.eu · la hemeroteca abierta

Lo que dicen y hacen con **fuente primaria**.

<p align="center"><img src="docs/img/realidad_tutorial.gif" alt="Recorrido rápido por la web: AHORA, DICEN, campaña, programas, HACEN, OPINAN, las secciones de METAPOLÍTICA, SOCIAL-LAB y About" width="560"></p>
<p align="center"><a href="docs/img/realidad_tutorial.mp4">Ver el recorrido en vídeo (13 s, MP4)</a></p>

Hemeroteca pública y autoactualizable de fuentes primarias: qué dicen y qué hacen las personas públicas, los partidos y los medios y, cuando se puede, su contraste con datos oficiales, siempre en relativo (euros constantes, por habitante, % del PIB) y con su tendencia. Incluye SOCIAL-LAB, un análisis de perfiles y de citas en redes con el SOCIESCORE, una medida pública y revisable que no da probabilidades de bot.

Paquete R + SQLite + web estática con Quarto. Transcripción local con Whisper y pyannote.

> **En construcción.** Lo que sale de procesos automáticos se publica como **«sin verificar»** hasta que lo revisa una persona. Ninguna etiqueta es un veredicto: cada resultado lleva su fuente, su método y su porqué.

> **Código abierto desde el 1 de diciembre de 2026**, dos días después de las elecciones generales del 29-N. La web está en [realidad.eu](https://realidad.eu) y el código en [github.com/cesarkero/realidad](https://github.com/cesarkero/realidad).

---

## Qué hay en la web

| Pestaña | Pregunta | Qué muestra |
|---|---|---|
| **AHORA** | ¿De quién se habla hoy? | Personas presentes en los medios del día, con su fuente primaria y lo analizado de cada una |
| **DICEN** | ¿Qué se dijo? | Programas, entrevistas y mítines transcritos: afirmaciones (dato, predicción, mensaje político), su contraste con series oficiales y el minuto exacto en el original; y lo dicho por cada cargo en el Congreso, el Senado y la Moncloa, con el orador que identifica la fuente |
| **HACEN** | ¿Qué hacen? | Ficha de cada persona: trayectoria oficial, formación, votaciones, presencia, intereses declarados y posibles discrepancias entre lo dicho y lo votado (candidatas, sin verificar) |
| **OPINAN** | ¿Quién escribe de quién? | Columnas de opinión: quién firma y de quién se escribe |
| **METAPOLÍTICA** | ¿Cómo es la clase política en conjunto? | Ratios (estudios, profesión), parentescos, contertulios con cargo, ausencia en las votaciones y cooperación internacional (en euros constantes y por habitante) |
| **SOCIAL-LAB** | ¿Cómo participa esta cuenta en la conversación? | Análisis de perfiles de YouTube y X con el SOCIESCORE (cinco ejes sobre los mensajes y las relaciones de un perfil; seudónimo para particulares) y análisis de citas: lo más nombrado y quién cita a quién. No puntúa personas ni da probabilidad de bot |
| **Campaña del 29-N** | ¿Qué se prometió en campaña? | Mítines con sus propuestas y argumentarios, programas electorales desglosados (qué se puede medir y qué no) y listas electorales |

Secuencia de lectura: AHORA (de quién se habla) → panel de la persona → DICEN (qué dijo, minuto → transcripción → original) → HACEN (su perfil).

## Principios

- **Solo fuentes primarias.** Cada documento, audio o página se archiva con su sha256, fecha y URL de origen. Lo dicho se transcribe del original (transcripción automática, sin verificar) y enlaza al minuto exacto; ningún modelo redacta ni resume lo que alguien dijo, y lo que propone un modelo va firmado y «sin verificar».
- **Reglas públicas y editables.** Todo lo que clasifica sin IA vive en [`modelo/`](modelo/) en CSV y TXT (publicidad, triaje de afirmaciones, trayectorias, familias, temas…). Cualquiera puede leerlas y proponer cambios.
- **Los modelos solo hacen trabajo técnico:** transcribir, localizar, proponer. Todo entra como candidato con su autoría (`regla:<nombre>-vN`, `asistente:claude` o una persona).
- **Local y abierto primero.** Reglas, léxicos y estadística frente a fuentes abiertas; la API de un modelo solo para lo que no resuelve lo local, y lo que acierta se convierte en regla reutilizable.
- **Equilibrio, no perfección.** Se mide el acierto de cada método frente a su coste y se publica su techo.
- **Respeto a los servidores.** robots.txt, pausas y un User-Agent propio; nada de sortear bloqueos. Lo que no se puede automatizar se hace «solo a mano».
- **Particulares, solo con seudónimo.** De las personas públicas, solo su papel público. Las cuentas de particulares aparecen en SOCIAL-LAB con seudónimo, nunca con su nombre ni su usuario, y se retiran a petición. No se publican domicilios ni datos de contacto, ni voces de oyentes.

## Cómo entra un dato

![Cebado de la base: fuentes primarias, captura con sha256, proceso local, base SQLite y publicación estática](docs/img/flujo_cebado.svg)

1. **Origen.** Parlamento y boletines (Congreso, Senado, BOE y diarios autonómicos), medios (radio, televisión, pódcast, prensa, canales oficiales) y datos abiertos (Wikidata, INE, Interior, Seguridad Social…).
2. **Captura.** Descarga respetuosa y copia íntegra en `fuentes/` con sha256: si la fuente se borra, queda la prueba.
3. **Proceso local.** Whisper large-v3-turbo + pyannote en dos GPU (con apoyo puntual en la nube), OCR para los PDF escaneados y lectores para cada boletín. Las reglas de `modelo/` clasifican y contrastan.
4. **Base.** SQLite con esquema migrado (`inst/sql/`), portable a PostgreSQL. Todo entra como candidato y cada cambio deja rastro en `historial`. Una persona verifica; lo demás se publica «sin verificar».
5. **Publicación.** Solo lo que sale de las vistas `v_publico_*` se exporta a JSON y Parquet, y Quarto genera una web estática. El equipo de trabajo no sirve nada a internet: la web se copia a un servidor aparte.

**Ritmo.** La cola de medios corre sin parar en tandas de 200 piezas y exporta DICEN cada 15 minutos; un proceso diario rehace AHORA, ratios, presencia y activos; el Senado se consulta una vez por noche, con 60 s entre peticiones.

### Procesos, etapa a etapa

<p align="center"><img src="docs/img/esquema_procesos.svg" alt="Flujo de procesos: fuentes, recoger, transcribir, analizar, publicar, web y servidor, con los scripts que corren solos en cada etapa y quién los lanza (servicio, cron, diario)" width="760"></p>

Cada caja es una carpeta de [`procesos/`](procesos/) con los scripts que corren solos y quién los lanza: **servicio** (siempre en marcha), **cron** (a una hora fija), **diario** (dentro de la lectura diaria) o ← el script que lo llama. Lo que se lanza a mano solo se cuenta.

## Monitor en vivo

![Monitor en vivo de recursos, costes y colas del proyecto, 11 de noviembre de 2026](docs/img/monitor_en_directo.png)

Captura del monitor local del 11-11-2026, mientras se recuperaba un atraso de transcripción. El monitor solo funciona en el equipo de trabajo: no forma parte de la web pública. Su código está en `procesos/90_mantener/monitor.py`; direcciones y puertos, en `procesos/local.env.sh` (ver [Qué no está y por qué](#qué-no-está-y-por-qué)). De arriba abajo:

- **Equipo y GPU.** CPU, RAM, disco y las dos tarjetas, cada una con lo que hace en ese momento (transcripción con Whisper y separación de voces de un programa concreto).
- **Fin previsto de lo atrasado, día a día.** Cuándo se acabaría la cola según el ritmo de cada momento: si la curva baja, se avanza. Las marcas verdes numeradas son cambios en el proceso (más GPU, apoyo en la nube…), para ver cuáles sirvieron.
- **Costes del proyecto.** Gasto en dinero medido (API, nube, electricidad) frente a costes imputados (amortización del equipo y tiempo dedicado). En ese mes, unos 74 € y ~0,01 € por hora de audio transcrita.
- **Cuándo acaba cada trabajo.** Captura y transcripción de lo atrasado, retranscripción con puntuación y descarga del BORME, con su fin estimado.
- **Colas y nube.** Lo pendiente de capturar y transcribir, lo hecho en 24 h, el estado de la máquina de transcripción en la nube y de los trabajos de descarga del mini PC auxiliar.

Las zonas pixeladas ocultan detalles de las máquinas y de dedicación personal.

## Estructura

<p align="center"><img src="docs/img/esquema_estructura.svg" alt="Carpetas del repositorio: qué es cada una y lo que contiene (familias de funciones de R, etapas de procesos, fuentes, páginas de la web…)" width="100%"></p>

Cada carpeta tiene su `LEEME.md`. `data/` y `notas/` solo existen en local: la base y los datos exportados se construyen con estos scripts, o se toman de la [minibase](#ver-la-web-en-local-con-la-minibase) para probar. Este esquema y el de procesos se generan solos desde la documentación del repositorio (ver [`docs/LEEME.md`](docs/LEEME.md)).

## Instalación

1. **R** 4.1 o posterior, con `devtools` y `remotes`. Desde la raíz del repositorio, instala las dependencias del paquete:

   ```r
   install.packages(c("devtools", "remotes"))
   remotes::install_deps(dependencies = TRUE)   # Imports y Suggests de DESCRIPTION
   devtools::test()                             # pruebas mínimas
   ```

2. **Quarto 1.6.x** (la web se construye y se prueba con la 1.6; otra versión puede cambiar las bibliotecas de OJS, y `web/_sin_terceros.R` avisa).
3. **Python 3** en un entorno `.venv`, solo para la parte que vayas a usar:

   ```bash
   python3 -m venv .venv
   .venv/bin/pip install -r py/requirements-asr.txt        # captura y transcripción (GPU)
   .venv/bin/pip install -r py/requirements-analisis.txt   # análisis local, OCR, Wikidata
   .venv/bin/pip install -r py/requirements-api.txt        # clientes de la API de Anthropic
   # o todo junto: .venv/bin/pip install -r py/requirements.txt
   ```

   Para separar voces hace falta un token de Hugging Face con acceso a los modelos de pyannote. Las claves van en un archivo privado fuera del repositorio (ver [Claves y datos privados](#claves-y-datos-privados)).

## Uso local

```r
devtools::load_all()
con <- db_conectar()   # data/realidad.sqlite
db_migrar(con)         # aplica las migraciones pendientes
```

Los cuadernos de [`procesos/`](procesos/) se renderizan en orden:

| Cuaderno | Qué hace |
|---|---|
| `00_BD.qmd` | Crea la base, aplica el esquema y carga un ejemplo **ficticio** |
| `01_Origenes.qmd` | Valida el catálogo de orígenes (`modelo/origenes/origenes.csv`) |
| `10_Congreso_Diputados.qmd` | Diputados de todas las legislaturas, grupos y formaciones |
| `11_Congreso_Intervenciones.qmd` | Intervenciones de la XV y texto de los Diarios de Sesiones |
| `12_Congreso_Votaciones.qmd` | Votaciones nominales y disciplina de grupo |
| `13_Contraste_Anunciado_Votado.qmd` | Contraste entre lo anunciado y lo votado |
| `14_Senado.qmd` | Senadores y Diario de Sesiones del Pleno |
| `20_Wikidata.qmd` | Propuestas de identificador de Wikidata (pendientes de verificar) |
| `30_Medios.qmd` | Canales, entrevistas y canales propios |
| `90_Publicar.qmd` | Exporta lo publicable a `web/datos/` y genera la web |

Para ver la web: `cd web && quarto render` y servir `web/_site` con cualquier servidor estático. La verificación de candidatos se hace con `verificador()`, una app local.

### Ver la web en local con la minibase

Construir la base entera lleva días y GPU. Para probar el programa y la web basta la **minibase**, una muestra congelada (01-12-2026) de la base y de los datos que lee la web:

1. Descarga `realidad_demo_<fecha>.tar.gz` de las [Releases](https://github.com/cesarkero/realidad/releases) del repositorio y descomprímelo.
2. Copia `demo.sqlite` a `data/realidad.sqlite` y la carpeta `datos/` a `web/datos/`.
3. `cd web && quarto render` y sirve `web/_site` (por ejemplo, `python3 -m http.server 4321 --directory _site`).

Es para probar, no para informarse: no se actualiza (la versión viva está en [realidad.eu](https://realidad.eu)), las transcripciones y afirmaciones son automáticas y **sin verificar**, y SOCIAL-LAB lleva perfiles con seudónimo y citas breves, sin nombre, usuario, foto ni contacto. Licencia y condiciones en el `LEEME.md` del paquete y en [`LICENSE-datos.md`](LICENSE-datos.md); correcciones y retiradas, en contacto@realidad.eu. Quien tenga su propia base puede generar otra minibase con `Rscript procesos/40_publicar/demo_minibase.R` (`demo_base()`, `demo_datos()` y `demo_comprobar()`, con la selección de tablas de `modelo/demo/tablas.csv`).

## Claves y datos privados

Este repositorio **nunca contiene claves** (API, tokens, contraseñas) ni datos privados (propuestas de visitantes con sus contactos, cuentas retiradas a petición). Cada persona que lo use **se hace cargo de sus propias claves**:

1. Crea una carpeta privada **fuera del repositorio y fuera de cualquier carpeta sincronizada** (Google Drive, Dropbox, OneDrive, Insync…), solo para tu usuario: `mkdir -p ~/privado/realidad && chmod 700 ~/privado/realidad`.
2. Centraliza ahí tus claves en un único archivo `.env` (permisos 600), con los nombres de variable de la plantilla de [`privado.ejemplo/`](privado.ejemplo/), que solo trae los nombres, sin valores. Rellena solo lo que vayas a usar.
3. Indica dónde está con la variable de entorno `REALIDAD_PRIVADO` (si no la defines, se usa `~/.realidad-privado`, que puede ser un enlace a la carpeta real). La leen R (`.dir_privado()`), Python (`os.environ`) y los lanzadores de `procesos/`.

En esa carpeta viven también `PETICIONES/` (propuestas recibidas, registros del panel de revisión) y `botlab/retiradas.csv` (cabecera de ejemplo en `privado.ejemplo/botlab/`). El lanzador con gasto de este repositorio (`procesos/90_mantener/api_lanzar.sh`) toma solo la clave que necesita, no la imprime, exige un tope de gasto y se para con un aviso si el archivo no está en `$REALIDAD_PRIVADO`. Si una clave llega a un repositorio, un chat o una carpeta sincronizada, revócala y crea otra: borrar el archivo no basta, porque queda en el historial.

## Datos abiertos (propuesta)

![Propuesta de publicación de datos abiertos: base privada, filtro, volcado versionado, revisión y GitHub Releases con espejos en Zenodo y Hugging Face](docs/img/flujo_datos_abiertos.svg)

La idea es publicar cada mes las bases completas de la web, listas para usar en R, Python o DuckDB, con licencia abierta:

- **Dónde:** un repositorio aparte, `realidad-datos`, con cada versión en GitHub Releases (hasta 2 GiB por archivo, sin límite total). Espejos en **Zenodo** (DOI citable y copia permanente) y **Hugging Face** (datos consultables en el navegador; transcripciones solo si lo permite la revisión jurídica).
- **Qué:** Parquet por tabla y una SQLite lista para consultar, con manifiesto, sumas sha256, sello de tiempo y una ficha con la cobertura, los métodos y su techo. Cada fila lleva su estado (candidata o verificada), su autoría y su fuente.
- **Qué no:** audio, archivos originales de terceros, comentarios y perfiles de particulares. Las transcripciones de medios, por niveles y tras revisión jurídica.
- **Cómo:** un script mensual exporta, comprueba (datos personales, tamaños, caídas de filas) y deja un borrador de versión. El único paso a mano es revisarlo y publicarlo; los espejos se actualizan solos.
- **Apoyo:** el botón «Sponsor» de GitHub podrá centralizar las donaciones (previsto con Open Collective, de cuentas públicas), junto al coste real del proyecto. Antes de activarlo se revisarán las obligaciones de información de la LSSI (art. 10).

## Qué no está y por qué

El repositorio trae el código, las reglas y la web, pero no todo lo que hace funcionar realidad.eu. Lo que falta, falta a propósito:

| Qué | Por qué no está |
|---|---|
| **Base de datos y datos** (`data/`, `web/datos/`, fuentes archivadas de `fuentes/`, audios y transcripciones) | Son datos, no código: se construyen en local con estos scripts. Muchos son de terceros (medios, boletines) o contienen datos personales. Los datos abiertos irán aparte (ver [Datos abiertos](#datos-abiertos-propuesta)) |
| **Valores de cada equipo** (`procesos/local.env.sh`) | Direcciones, puertos, alias ssh, carpetas remotas y discos de respaldo. El código del monitor, el panel de propuestas, el etiquetador, la nube, vast.ai y el mini PC sí está, sin ningún valor propio: cada uno pone los suyos copiando la plantilla documentada `procesos/local.env.ejemplo.sh`. Sin una variable de destino, el script lo dice y no hace nada |
| **Propuestas de visitantes y su correo** | Las propuestas, sus datos de contacto, la clave del panel y las reglas de filtrado viven fuera del repositorio |
| **Servidor de la web y programación del equipo** | Configuración del servidor de la red de casa (direcciones, puertos, túnel y reglas de acceso), su instalación, el crontab y la unidad de arranque |
| **Estado de las cuentas de nube y listas propias** | Notas de la cuenta de nube y listas de canales y máquinas de este equipo (hay plantillas `*.ejemplo.txt`) |
| **`notas/`** | Planes y decisiones internas del día a día. El método público está en `about/` y en las páginas de metodología de la web |
| **Web completa (beta) y su construcción** | Versión con datos de nivel completo, solo para el responsable |
| **Listas de retiradas a petición, costes propios y plantillas de correo** | Identificarían a quien pidió salir o son datos personales del responsable. Solo se publican las retiradas por regla, sin datos personales (`modelo/publicar/retiradas.csv`) |

Algunos scripts que sí están llaman a otros que no (por ejemplo, la publicación horaria llama a la construcción de la beta): en tu equipo esas llamadas simplemente no tendrán efecto o habrá que quitarlas.

**Comentarios del código.** Muchos comentarios citan notas internas (`notas/plan_….md`) o a los «subagentes» de cada pestaña: son referencias al cuaderno de trabajo, que no se publica. El método de cada paso está en la metodología de la web y en `about/`.

### Nombres internos y pestañas

Las pestañas cambiaron de nombre varias veces; el código conserva los nombres originales (funciones, archivos de datos y carpetas):

| Nombre interno (código y datos) | Pestaña en la web | Exportador |
|---|---|---|
| `hoy` | AHORA | `hoy_exportar()` → `hoy.json` |
| `hechos` | DICEN | `hechos_exportar()` → `hechos/` |
| `verdad` | HACEN | `exportar_publico()`, `presencia_exportar()` |
| `opinion` | OPINAN | `opinion_exportar()` → `opinion.json` |
| `metapolitica` | METAPOLÍTICA | `metapolitica_exportar()`, `tertulias_exportar()` |
| `botlab` | SOCIAL-LAB | `botlab_exportar()`, `botlab_exportar_perfiles()` |

Las direcciones antiguas de la web (`hoy.html`, `hechos.html`, `opinion.html`, `bot-lab.html`…) redirigen a las nuevas.

## Licencias

Copyright 2026 César Arquero Cabral, bajo el nombre de proyecto realidad.eu (el responsable que figura en el [aviso legal](https://realidad.eu/aviso-legal.html)).

- Código: EUPL-1.2 ([`LICENSE`](LICENSE)); las obras derivadas que se distribuyan siguen abiertas.
- Reglas, textos y datos propios: CC BY 4.0 ([`LICENSE-datos.md`](LICENSE-datos.md)); procedencia de cada carpeta de reglas en [`modelo/PROCEDENCIA.md`](modelo/PROCEDENCIA.md).
- Lo que no es del proyecto conserva su licencia: fotos (autor y licencia en cada una), contenidos de medios (citados con su fuente y enlace al original; su alcance está en revisión jurídica), documentos oficiales (Ley 37/2007) y Wikidata (CC0).
- Logos de medios y de entidades: de Wikimedia Commons, con su autor y licencia ([`modelo/medios/logos.csv`](modelo/medios/logos.csv) y [`web/img/coop/CREDITOS.md`](web/img/coop/CREDITOS.md)); las marcas son de sus titulares y solo identifican a la entidad.
- Bibliotecas, iconos y tipografía de terceros (d3, htl, Inputs, marked, MathJax, DOMPurify, Lucide, Oswald): cada una con su licencia, con los textos completos en [`docs/TERCEROS.md`](docs/TERCEROS.md).
- Fotos de personas que se ven en las capturas de este README (`docs/img/`): de Wikimedia Commons y del Congreso de los Diputados, con el autor y la licencia de cada una en [`docs/img/CREDITOS.md`](docs/img/CREDITOS.md).

## Contacto

Correcciones, retiradas y propuestas: `contacto@realidad.eu` (y el botón «Proponer un cambio» de la web). Las propuestas se revisan una a una antes de aplicar nada. Cómo proponer un cambio de regla o avisar de un dato erróneo: [`CONTRIBUTING.md`](.github/CONTRIBUTING.md). Fallos de seguridad: [`SECURITY.md`](.github/SECURITY.md). **Retiradas y datos personales, siempre por correo, nunca en una incidencia pública.**

Derechos de protección de datos (arts. 15-22 RGPD): el mismo correo; respuesta en un mes como máximo. Responsable, base legal y derechos: [aviso legal](https://realidad.eu/aviso-legal.html); cómo se corrige un dato publicado: [Correcciones](https://realidad.eu/about.html#correcciones).
