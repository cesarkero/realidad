# procesos/

Todo lo que se ejecuta, ordenado por **etapa del dato**: recoger → transcribir → analizar → publicar, más lo transversal. La lógica vive en `R/` (el paquete); estos scripts solo la llaman. Se lanzan siempre **desde la raíz** del repositorio.

- `_params.R`: rutas y parámetros comunes.
- `local.env.sh`: valores de este equipo (IP, puertos, servidor, discos de respaldo). No se publica; la plantilla documentada es `local.env.ejemplo.sh`. Lo leen el shell (`.`), Python (`local()`, de `procesos/local_env.py`) y R (`.local_env()`, de `R/local_env.R`). Sin una variable de destino, el script lo dice y no hace nada.
- `PARAR_*`: marcadores para parar un servicio (los crea y borra `90_mantener/parar_todo.sh`).

«Vivo» quiere decir que corre solo (cron, servicio o llamado por otro proceso); «a mano», que lo lanza una persona cuando hace falta.

## 00_cuadernos · carga inicial (Quarto, en orden)

| Archivo | Qué hace |
|---|---|
| `00_BD.qmd` | Crea la base, aplica el esquema y carga un ejemplo ficticio |
| `01_Origenes.qmd` | Valida el catálogo de orígenes (`modelo/origenes/`) |
| `10_Congreso_Diputados.qmd`, `11_Congreso_Intervenciones.qmd`, `12_Congreso_Votaciones.qmd`, `13_Contraste_Anunciado_Votado.qmd`, `14_Senado.qmd` | Diputados, intervenciones, votaciones, contraste anunciado-votado y Senado |
| `20_Wikidata.qmd` | Propuestas de identificador de Wikidata |
| `30_Medios.qmd` | Canales, entrevistas y canales propios |
| `90_Publicar.qmd` | Exporta lo publicable a `web/datos/` y genera la web |

Todos son «a mano».

## 10_recoger · traer fuentes primarias

| Archivo | Qué hace | Quién lo llama |
|---|---|---|
| `mitines_yt.R` | Descarga los mítines de los canales oficiales de YouTube y, detrás, el resto de la cola, a ritmo de reproducción y con presupuesto diario; también notas y agendas de las webs de partido y `directo.json` | servicio `realidad-mitines-yt` (hasta `mitines_yt_fin` de `modelo/calendario.csv`; vacía = sin fin) |
| `yt_probar.sh` | Una petición de prueba a YouTube para reabrir la cola tras un bloqueo | `40_publicar/diario.R` |
| `emisores_bucle.sh` | Telegram y Bluesky de los emisores de mítines, cada 3 h | servicio `realidad-emisores` (hasta la fecha de `modelo/calendario.csv`) |
| `emisores_leer.R` | Una pasada de los emisores: lee, archiva y detecta mítines y directos (`emisores_leer()`, `R/emisores_leer.R`) | `emisores_bucle.sh` |
| `senado_noche.sh` | Actualiza el Senado una vez por noche, 60 s entre peticiones | servicio `realidad-senado` |
| `R/prensa_sitemaps.R`, `R/prensa_persona.R` (funciones) | Titulares desde los sitemaps que anuncia cada `robots.txt`, y piezas donde sale una persona | `diario.R` (en un `Rscript` aparte) |
| `prensa_local.sh` | Recoge la prensa local que descarga el mini PC | `diario.R` (solo con el mini PC) |
| `cooperacion_vigilar.R` | Vigila las fuentes de cooperación internacional | `diario.R` |
| `contertulios_fotos.sh` | Fotos de Wikidata (extracto local) para contertulios sin foto | `diario.R` |
| `botlab_canales_nuevos.R` | Canales nuevos para SOCIAL-LAB | `diario.R` |
| `congreso_votaciones.R` | Votaciones nominales del Congreso | a mano; `00_cuadernos/12_Congreso_Votaciones.qmd` |
| `congreso_diarios_historicos.R`, `congreso_diarios_nuevos.R`, `senado_cargar_historico.R` | Carga de los Diarios de Sesiones ya descargados (Congreso y Senado) | a mano. Congreso hecho (el primero salió de `30_analizar/cola_cpu.sh` el 2026-11-30); Senado XII-XIV lanzado el 2026-11-30 (unidad `realidad-tarea-senado-historico`) |
| `boe_historico.R`, `moncloa_historico.R` | Sumarios del BOE 1977-2008 y referencias de la Moncloa, por meses | a mano; hechos el 2026-11-10 y el 2026-11-14 (reanudables) |
| `borme_descargar.R` | Sumarios y PDF del BORME, sección A | a mano (piloto) |
| `borme_leer.R`, `invente_leer.R`, `borme_cruce.R` | BORME: lectura de los PDF con minimización, entes del INVENTE guardado y cruce con los diputados (`R/borme.R`) | a mano (piloto) |
| `congreso_a_mano.md` | Cómo bajar a mano los datos abiertos del Congreso si bloquea la descarga automática | lo carga `congreso_manual_cargar()` (diario) |
| `wikidata_extraer.py`, `wikidata_extraer_entidades.py`, `wikidata_extraer_obras.py` | Extracto local del volcado de Wikidata (personas, parentescos, etiquetas, entidades, obras) | a mano, con cada volcado nuevo (`python3 -I`) |
| `R/cnmv_participaciones.R` (función) | Participaciones significativas declaradas en la CNMV | a mano |
| `fuentes_peinar.R` | Peinado reanudable de listados oficiales de cargos (`fuentes_peinar()`, con el cliente prudente de `R/fuentes_red.R`) | a mano; también en el mini PC |
| `pe_meps.R` | Eurodiputados españoles desde los datos abiertos del Parlamento Europeo, por etapas (`pe_meps()`) | a mano |
| `firmas_wikidata.R` | Foto de Wikidata para firmas y contertulios (`firmas_wikidata()`, `--refiltrar`) | `contertulios_fotos.sh`, o a mano |
| `R/wikidata_tablas.R`, `R/estudios_wikidata.R`, `R/ratios_wikidata.R`, `R/perfil_mediatico_wikidata.R`, `R/fuentes_wd.R` (funciones, ronda 5) | Tablas y extractos del volcado local de Wikidata para el extracto, ESTUDIOS, RATIOS, Activos y FUENTES (sin red) | a mano |
| `R/bluesky_perfiles.R`, `R/boe_2a_titulos.R`, `R/municipios_es.R`, `R/intereses_ocr.R` (funciones) | Perfiles de Bluesky y títulos II.A del BOE para Activos; gazetero de municipios; OCR de las Declaraciones de Intereses | a mano; el OCR, `intereses_cargar()` (`30_analizar/cola_cpu.sh`) |
| `botlab_cresci2017.R` | Conjunto etiquetado Cresci-2017 (referencia académica de SOCIAL-LAB) | a mano |
| `encuestas_cis_descargar.R [estudio]` | Documentos y microdatos de un estudio del CIS en `fuentes/CIS/<estudio>/`, con manifiesto sha256 | a mano (el 3584 ya está) |
| `encuestas_referencias_descargar.R` | Tablas del INE y del BOE de referencia para ENCUESTAS | a mano (ya descargado) |
| `x_cargos.R` | Publicaciones nuevas de las cuentas oficiales de cargos en X (`regla:x-cargos-v1`; subtope de 12 USD al mes) | `diario.R` |
| `x_verificar_wikidata.R [--real]` | Comprueba las cuentas de X frente a Wikidata (P2002 vigente; `regla:fuentes-redes-v1`), sin red | a mano |

## 20_transcribir · de audio a texto con voces

| Archivo | Qué hace | Quién lo llama |
|---|---|---|
| `cola_medios.sh` | Bucle de la cola de medios | servicio `realidad-cola-medios` |
| `procesar.R` | Una tanda: captura, transcripción, exportación de DICEN cada 15 min y, al acabar, lanza `30_analizar/posproceso.R` | `cola_medios.sh` |
| `asr_servidor.sh` | Servidores de transcripción (Whisper) y voces (pyannote), uno por GPU (`asr_servidor.py`; socket solo para el propio usuario) | servicios `realidad-asr0` y `asr1` |
| `transcribir.py`, `diarizar.py` | Transcripción (faster-whisper) y separación de voces (pyannote) de un audio; pasan el trabajo al servidor de la GPU si está vivo | `R/captura.R`, el servidor ASR, vast.ai y la nube |
| `cotejar.py` | Cotejo palabra a palabra entre una transcripción oficial y una de Whisper | `R/` (entrevistas, mítines, Moncloa) |
| `directo_vivo.py`, `directo_registrar.py` | Piloto de análisis en vivo de una radio en abierto y registro del directo terminado como pieza normal | a mano (piloto del 2026-11-13) |
| `rehacer_asr.sh`, `rehacer_asr.R` | Retranscripción local de una lista de piezas | unidades `realidad-rehacer1` y `rehacer2` (`arrancar_systemd.sh rehacer1 rehacer2`); el vigía las relanza si aparece una lista nueva |
| `rehacer_vast.sh`, `rehacer_vast.R`, `vast_control.R`, `vast_lanzar.sh` | Retranscripción con GPU alquilada en vast.ai (solo anfitriones del EEE; topes de 8 $, 12 h y 4 máquinas) | a mano (latente desde el 2026-11-11); el monitor consulta `vast_ctl.py json`, sin registro |
| `nube/` | Transcripción en Google Cloud (máquinas, lotes y trabajador; ver su `LEEME.md`). Zonas solo de la UE (`GCP_ZONAS`), `NUBE_MAQUINAS` máquinas y como mucho `MAX_ARRANQUES` arranques por máquina y día; canales primero o fuera en `modelo/medios/nube.csv` | a mano |

## 30_analizar · clasificar, contrastar y puntuar

| Archivo | Qué hace | Quién lo llama |
|---|---|---|
| `posproceso.R` | Tras cada tanda: afirmaciones, cortes, triaje, limpieza, agrupación, voces, contraste, verificador y exportación | `20_transcribir/procesar.R` |
| `voces.R` | Quién habla en cada transcripción (`voces()` en `R/voces.R`, regla:voz-v1; antes Python, R desde el 25-11) | `posproceso.R` |
| `fuentes_electos.R` | Cruce de concejales de Madrid y boletines municipales con los candidatos de 2026 (`R/fuentes_electos.R`; `--cargar` escribe `persona_fuente`; antes Python) | a mano |
| `vivo_reglas.R` | Reglas de DICEN aplicadas a frases sueltas (piloto en vivo) | `procesos/20_transcribir/directo_vivo.py` |
| `cola_cpu.sh` | Cola de CPU en horas de poca carga, una tarea a la vez | servicio `realidad-cola-cpu` |
| `verificador.py` | Verificador local por capas (127.0.0.1; solo Host propio y `/verificar` por POST en JSON); `verificador_indice.R` cada 6 h | servicio `realidad-verificador`; lo consultan `posproceso.R` (`verificador_lote()`) y `directo_vivo.py` |
| `etiquetar.py`, `etiquetar.html`, `revision_azar.py`, `revision.html` | Etiquetado a mano de SOCIAL-LAB y revisión al azar de afirmaciones (LAN y WireGuard) | servicio `realidad-etiquetar`, solo por nombre (`arrancar_systemd.sh etiquetar`) desde el 2026-11-30 |
| `tono_local.py` (con `api_tono.py`, `tono_lexico_flags.R`), `botlab_menciones.py` (con `botlab_datos.py`), `limpieza_local.py` | Tono de SOCIESCORE en CPU, menciones de SOCIAL-LAB y limpieza destilada de afirmaciones | `diario.R` |
| `api_*.py` | Clasificación, fuentes, validación, tono y postura con la API de Anthropic | solo con `procesos/90_mantener/api_lanzar.sh` (con `--tope`), preguntando antes |
| `botlab_lenguaje.R`, `botlab_amplitud.R` | Uso del lenguaje y Amplitud de SOCIAL-LAB | `diario.R` |
| `botlab_autorepeticion.R` | Autorrepetición y dispersión de SOCIAL-LAB (`autorepeticion.tsv`, todos los pares; antes Python) | a mano; `R/botlab.R` lee el TSV |
| `botlab_amplitud_x.R`, `botlab_probar_eje.R` | Diagnóstico y pruebas de variantes del SOCIESCORE | a mano |
| `compromisos_calcular.R` | Compromisos de miembros del Gobierno: cálculo y exportación | a mano (el diario llama a las funciones directamente) |
| `fuentes_cobertura.R`, `fuentes_diagnostico_vacias.R` | Cobertura de fuentes y fichas vacías de las listas de 2026 (sin red; `R/fuentes_cobertura.R`) | a mano |
| `boe_altos_enlazar.R`, `pe_enlazar.R` | Enlace de candidatos con altos cargos del BOE II.A y con eurodiputados (`--cargar` escribe `persona_fuente`) | a mano |
| `contertulios_filtrar.R` | Filtro de seguridad de las fotos de Wikidata de contertulios | `10_recoger/contertulios_fotos.sh` |
| `botlab_candidatos.R` | Candidatos a entes nuevos de las citas de SOCIAL-LAB (no se publica) | a mano |
| `verificador_indice.R` | Índice local de verificaciones publicadas (capa 4 del verificador) | `verificador.py` (servicio `realidad-verificador`), cada 6 h |
| `encuestas_referencias.R` | Tablas de referencia de ENCUESTAS en `data/encuestas/` (JEC 2023, CER, Censo, Padrón, ECP) y comprobación del art. 162 | a mano |
| `encuestas_estimar.R [B]` | Bootstrap de la estimación del CIS 3584 (500 réplicas, semilla 3584) | a mano, como `realidad-tarea-encuestas` |
| `afirmaciones_atribuidas.R [fuente] [desde] [hasta] [--aplicar]` | Afirmaciones (fuente: moncloa, intervencion o publicacion) con el orador que identifica la fuente (`regla:atribucion-v1`); sin `--aplicar` solo mide | a mano, como `realidad-tarea-atribuidas-*` |

## 40_publicar · de los datos a la web

| Archivo | Qué hace | Quién lo llama |
|---|---|---|
| `diario.R` | Lectura diaria completa (desde las 07:15) y modos `hora` y `wayback` | cron |
| `botlab_seudonimos.R` | Seudónimos de SOCIAL-LAB (`botlab_seudonimos()`, sal privada; `--de`, `--inverso`) | `diario.R` |
| `exportar_hechos.R` | Exportación de DICEN en segundo plano; incremental: sale en segundos si nada cambió, `--completa` la fuerza | `procesar.R` y `posproceso.R` |
| `tarea_hora.sh` | Tarea de cada hora: AHORA (`diario.R hora`), `publicar_hora.sh` y Wayback, con cerrojo | cron (minuto 5) y la unidad de arranque |
| `publicar_hora.sh` | Copia los datos a la web construida y la sube al servidor | `tarea_hora.sh` |
| `publicar_minipc.sh` | Única vía de subida de la web, con exclusiones y comprobaciones | `publicar_hora.sh`, o a mano |
| `beta_construir.sh` | Web beta completa (solo el responsable) | `publicar_hora.sh` |
| `excluir.txt` | Lo que nunca llega a la web servida ni al servidor (`rsync --exclude-from`) | `publicar_hora.sh`, `beta_construir.sh`, `publicar_minipc.sh` |
| `glosario_generar.R`, `correcciones_generar.R`, `lenguajes_generar.R` | Glosario, registro de correcciones, lenguajes y tamaño del código (una foto diaria de archivos, líneas y peso sin espacios en `data/lenguajes_historico.csv`; del 24 al 26-11, de los respaldos diarios con `--copia=<carpeta> --fecha=<día>`) del cuadro Proceso | `diario.R`, `publicar_hora.sh` |
| `demo_minibase.R` | Minibase de demostración (`demo_base()` y `demo_datos()`, política en `modelo/demo/tablas.csv`) empaquetada en `data/demo/` para una Release | a mano, tras la revisión jurídica |
| `encuestas_exportar.R` | Datos de ENCUESTAS (`web/datos/encuestas/`) | a mano |
| `tarjetas_generar.sh` (+ `tarjetas_generar.mjs`) | Tarjetas 1200 × 630 para redes en `web/img/tarjetas/` (sin AHORA, HACEN ni OPINAN) | a mano, tras un render |
| `beta_exportar.R [hechos] [botlab] [menciones]` | Datos de nivel «completo» de la beta con la base del día | `beta_construir.sh` (cron) |

## 80_atender · contacto y propuestas

| Archivo | Qué hace | Quién lo llama |
|---|---|---|
| `peticiones.py` | Recepción de propuestas (4324) y panel de revisión con clave (4325), solo en la red local y WireGuard | unidad `realidad-peticiones` |
| `peticiones_lib.py` | Lo común: lectura de los registros JSONL (vale la última línea de cada id) y carga de los scripts hermanos | los demás scripts de la carpeta |
| `peticiones_clasificar.py` | Capa 2: clasificación local de las propuestas nuevas (no ejecuta nada de lo recibido) | `peticiones.py`, cada 5 min |
| `correo_lanzar.sh` | Lanzador de los scripts del correo: carga solo sus variables | `peticiones.py`, `peticiones_hecho.py`, o a mano |
| `correo_recoger.py` | Recoge el correo de contacto@ al registro (solo lectura del buzón); acuse y ocultación cautelar de retiradas | `peticiones.py`, cada 10 min |
| `correo_borrador.py` | Borradores de acuse en el buzón (nunca envía) | `peticiones.py`, cada 10 min y tras un cambio de estado |
| `correo_respuestas.py` | Un correo como mucho a quien propuso: agradecimiento o créditos | `peticiones.py`, cada 10 min y tras un cambio de estado |
| `peticiones_agradecimientos.py` | `web/datos/agradecimientos.json` (Mejoras de la comunidad, About): solo lo que se publica desde el panel | `peticiones.py`, tras un cambio de estado; `peticiones_hecho.py` |
| `peticiones_ocultar.py` | Ocultación cautelar de perfiles de SOCIAL-LAB: lista, aplica y comprueba; con líneas ilegibles en el registro, no se publica | `publicar_minipc.sh`, `correo_recoger.py`, el panel |
| `peticiones_hecho.py` | Marca una propuesta aprobada como aplicada y, si se pide, «Hecho» | a mano |

## 90_mantener · que todo siga en marcha

| Archivo | Qué hace | Quién lo llama |
|---|---|---|
| `arrancar_systemd.sh` | Arranca (idempotente) los servicios como unidades de systemd de usuario | al encender el equipo, el vigía o a mano |
| `parar_todo.sh` | Para los servicios del proyecto | a mano |
| `respaldo_bd.sh` | Copia diaria de la base y del código a `RESPALDO_DEST` y tercera copia en `RESPALDO_DRIVE` (y al encender, si falta) | cron |
| `botlab_pruebas.R` | Paquete de pruebas (sha256) de un perfil con mensajes graves; no se publica | a mano |
| `aligerar.R` | Aligerado semanal del audio a `ALIGERAR_DEST` | cron, domingo 06:00 |
| `formato_comprobar.R` | Comprueba que un cambio de formato no cambia el código (compara tokens de R) y lista las líneas de más de 80 caracteres | a mano, y `formato_compactar.R` |
| `formato_compactar.R` | Junta en una línea las llamadas partidas que caben en 80 caracteres y agrupa argumentos sueltos; solo sustituye si el comprobador dice «igual» | a mano |
| `formato_partir_textos.R` | Parte en trozos de `paste0()` los textos de una línea que la dejan por encima de 80 caracteres (mismo valor); después, `formato_comprobar.R` | a mano |
| `formato_partir_codigo.R` | Parte las líneas de código largas donde un salto no cambia nada (tras «,», «(», operadores, «)» de if/function, else) y sube los comentarios del final de línea; después, `formato_comprobar.R` | a mano |
| `formato_sql.R` | Reparte por cláusulas y a 80 caracteres los SQL de varias líneas (solo espacios fuera de comillas); después, `formato_comprobar.R --sql` | a mano |
| `formato_sh_comprobar.sh` | Lo mismo para shell: compara el árbol sintáctico (`shfmt --to-json`, sin posiciones ni comentarios) de antes y después, pasa `bash -n` y lista las líneas de más de 80 | a mano, en cada tanda de formato |
| `formato_sh_comentarios.R` | Junta los párrafos de comentario partidos (si así ocupan menos líneas), parte por palabras los comentarios de shell de más de 80 (mismo prefijo, sangría de listas y de «Uso:») y sube encima los comentarios del final de una orden | a mano, en cada tanda de formato |
| `formato_sh_partir.R` | Parte las órdenes de shell de más de 80 con «\», solo fuera de comillas: antes de «\|», «&&» o «\|\|» y, si no, entre argumentos; no toca heredocs ni cadenas | a mano, en cada tanda de formato |
| `formato_py_comprobar.py` | Lo mismo para Python: compara el árbol sintáctico (`ast.dump`) de antes y después; en los docstrings no cuentan los espacios, en el SQL los saltos de línea y su sangría, y dos `import` seguidos cuentan como uno | a mano, en cada tanda de formato |
| `formato_py_tanda.sh` | Una tanda de formato de Python de principio a fin: `formato_py_tanda.sh <carpeta> <archivos>` la prepara aparte y dice si cada archivo sale «igual»; `--instalar <carpeta>` hace la copia previa y cambia solo los «igual» | a mano, por carpetas |
| `formato_py_partir.py` | Segundo paso tras `ruff format` (`.ruff.toml`): junta y reparte comentarios y docstrings por párrafos, parte imports largos, cadenas en trozos seguidos (fuera de las llaves de una f-string) y SQL antes de AND, WHERE, FROM… (fuera de los `'…'`) | a mano, en cada tanda de formato |
| `api_lanzar.sh` | Único lanzador de la API de Anthropic: toma la clave del archivo privado, exige `--tope` y tapa la clave | a mano |
| `minipc/` | Trabajos auxiliares en el mini PC: `estado.sh` (lo lee el monitor) y `tareas/` reutilizables (`cola/`, `prensa_local/`, `relleno/`); los ya hechos, en `99_archivo/minipc_tareas/`. Privados: `trabajos.csv` y `LEEME.md` (instalación) | a mano |
| `servidor/` | Configuración del servidor de la web en el mini PC (Caddy; privada: describe la red de casa) | — |
| `programacion/` | Plantillas del crontab del proyecto y de la unidad de arranque, con `__RAIZ__` en vez de la ruta; `comparar.sh` dice si lo instalado coincide (`--guardar` lo copia a las plantillas, `--instalar` las instala con copia previa) | a mano |
| `encuestas_comprobar_js.mjs` | Comprueba que el JavaScript de ENCUESTAS da lo mismo que R | `tests/testthat/test-encuestas.R` |
| `minipc/archivo_audio.py`, `minipc/traer_audio.sh` | Archiva en el mini PC el audio ya transcrito (sha256 y borrado local) y lo trae de vuelta | a mano (`realidad-tarea-audio-minipc`) |

## 99_archivo

Scripts de un solo uso ya terminados (no publicados). `99_archivo/fuentes/` guarda los que vivían en las carpetas de `fuentes/`, con la misma ruta.

## Scripts de Python por etapa

Vinieron de `py/` el 2026-11-23. Qué hace cada uno y quién lo llama: `notas/inventario_py.md`. El 2026-11-24 (ronda 3 de `notas/plan_limpieza.md`) se fusionaron tres y siete pasaron a R; en la ronda 4, otros once de `10_recoger` pasaron a R y `api_webs.py` se archivó; en la ronda 5, dieciséis más (Wikidata, enlaces de FUENTES, SOCIAL-LAB, verificador y aligerado); los viejos están en `99_archivo/py/`. Los grupos que se cargan entre sí van en la misma carpeta.

- **10_recoger:** `wikidata_extraer.py`, `wikidata_extraer_entidades.py`, `wikidata_extraer_obras.py` (el piloto `subs_localizar.py` se archivó el 2026-11-30 en `99_archivo/10_recoger/`)
- **20_transcribir:** `asr_servidor.py`, `cotejar.py`, `diarizar.py`, `directo_registrar.py`, `directo_vivo.py`, `transcribir.py`, `vast_ctl.py`, `vast_lote.py`, `vast_rehacer.py`, `vast_validar.py`, `vast_vigilante.py`
- **30_analizar:** `api_clasificar.py`, `api_fuentes.py`, `api_postura.py`, `api_tono.py`, `api_validar.py`, `botlab_casi_iguales.py`, `botlab_datos.py` (gemelo de `R/botlab_datos.R` que importa `botlab_menciones.py`), `botlab_menciones.py`, `botlab_temas_v4.py`, `etiquetar.html`, `etiquetar.py`, `limpieza_local.py`, `revision.html`, `revision_azar.py`, `tono_lexico_flags.R`, `tono_local.py`, `verificador.py`
- **40_publicar:** ninguno (la demo estática antigua, `demo_construir.sh` con `demo_muestra.py` y `demo_posproceso.py`, pasó a `99_archivo/40_publicar/` el 2026-11-25; la sustituye la minibase, `demo_minibase.R`)
- **80_atender:** `correo_borrador.py`, `correo_recoger.py`, `correo_respuestas.py`, `peticiones.py`, `peticiones_agradecimientos.py`, `peticiones_clasificar.py`, `peticiones_hecho.py`, `peticiones_lib.py`, `peticiones_ocultar.py`
- **90_mantener:** `monitor.py`, `monitor_ui.js`, `vigia.py`
