# data/

Lo que genera el proyecto y no es fuente primaria: la base, los resultados intermedios, las colas y los registros. Las fuentes primarias archivadas están en `fuentes/` (2026-11-24). Nada de esta carpeta se publica en el repositorio, salvo este LEEME.

| Ruta | Qué es |
|---|---|
| `realidad.sqlite` | Enlace a la base de datos, que vive en `data/base/realidad.sqlite` (WAL: su `-wal` y su `-shm` se crean allí). `data/base/` no se sincroniza con Google Drive (regla de Insync desde su creación). Insync corrompió la base al sustituir su `-shm` en la ruta antigua el 29-11 (`notas/plan_base.md`); no se vuelve a poner un archivo real en `data/realidad.sqlite`. El esquema está en `inst/sql/` |
| `botlab/` | Resultados intermedios de SOCIAL-LAB (amplitud, autorrepetición, seudónimos, pruebas del eje) |
| `cache/` | Cachés de DICEN (cortes intentados, términos, contrastes) |
| `contexto/` | Pasadas de contexto con modelos locales |
| `relativo/` | Contraste en relativo de las cifras de DICEN (`regla:relativo-v1`) |
| `verificador/` | Estado y registro del verificador |
| `api/` | Entradas, salidas y copias de los lanzamientos de la API de Anthropic (`procesos/90_mantener/api_lanzar.sh`) |
| `compromisos/` | Registros y CSV del cálculo de compromisos de miembros del Gobierno |
| `demo/` | Descargas para la demo del repositorio público |
| `encuestas/` | Microdatos y resultados de ENCUESTAS (CIS) |
| `fuentes_citadas/` | Propuestas de estado de las fuentes citadas en la prensa |
| `listas/` | Fusiones de entes y cobertura de las listas electorales |
| `local/` | Series oficiales cargadas a mano (`R/cargador_local_manual.R`; se crea al usarla) |
| `minipc/` | Lo que se trae del mini PC: descargas comprimidas y resultados de sus tareas |
| `opinion/` | Firmas y entes descartados en OPINAN |
| `promesas/` | Desenlace de promesas por tipo y normativa |
| `vast/` | Cola, control y registros de la retranscripción en vast.ai; `condenadas/`, las marcas y metadatos de las transcripciones apartadas o revertidas (los JSON, comprimidos en `archivo/vast/`; ver su LEEME) |
| `verdad/` | Cobertura de prensa por persona y propuestas para transcribir |
| `voces/` | Afirmaciones corroboradas por voz |
| `medios/` | Estado de la cola de medios y de YouTube: marcador de pausa `.yt_bloqueo`, `yt_actividad.csv`, marcas `.hecho_*` del diario, estado de `mitines_yt`, del monitor y de costes; listas de retranscripción (`rehacer/`) y subtítulos (`subs_localizar/`) |
| `registros/` | Registros de servicios: `medios/` (cola, diario, publicación, posproceso, servidores de transcripción, mítines, monitor, pruebas de YouTube), `cpu/`, `respaldo/`, `vigia/` y `pyannote/` (lanzador de la API de pyannote) |
| `respaldo_drive/` | Tercera copia del respaldo diario de la base, comprimida y comprobada con sha256 (las 2 últimas; `procesos/90_mantener/respaldo_bd.sh`, variable `RESPALDO_DRIVE`) |
| `copias/` | Carpeta temporal del respaldo de la base (`.respaldo_tmp/`); vacía entre respaldos |
| `archivo/` | Trabajos cerrados que se conservan (Azure, CPU local, experimentos de medios, vast.ai, mini PC, pyannote, lote del verificador…), lo voluminoso en `.tar.zst` con sha256; qué es cada cosa y cómo recuperarla, en su `LEEME.md` |

## Archivos ocultos de la raíz

Son normales; no hay que borrarlos.

- **`.*.lock` y `.asr_servidor.lock.*`:** cerrojos de `flock`, uno por script (cola, diario, tarea horaria, publicación, respaldo, vigía, Senado, nube, retranscripción…), para que no corran dos veces a la vez. El archivo vacío se queda aunque nadie lo use: el cerrojo es el bloqueo, no el archivo.
- **`.asr_gpu<n>.<carril>.sock` y `.estado.json`:** conexión y estado de los servidores de transcripción en marcha (`procesos/20_transcribir/asr_servidor.py`).
- **`.lenguajes_firma`, `.retipar_marca`:** marcas para no repetir trabajo (`lenguajes_generar.R`, `posproceso.R`).
- **`vigia.json`, `vigia_estado.json`:** alertas y estado del vigía (`procesos/90_mantener/vigia.py`).

Un cerrojo o una marca que ningún script use se puede borrar: antes, buscar su nombre en `procesos/`, `R/` y el crontab.
