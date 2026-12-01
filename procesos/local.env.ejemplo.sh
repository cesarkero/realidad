# Plantilla de valores locales (2026-11-17; documentada el 2026-11-25).
#
# Copiar a procesos/local.env.sh (fuera del repositorio) y poner los valores
# de cada equipo: rutas, IP, puertos, alias ssh y carpetas remotas. Las
# claves NO van aquí: siguen en $REALIDAD_PRIVADO/.env.
#
# Formato: NOMBRE="valor", una variable por línea, sin órdenes ni $VARIABLES
# (también lo leen Python y R como texto). Lo cargan el shell con «.»,
# Python con local("NOMBRE") (procesos/local_env.py) y R con
# .local_env("NOMBRE") (R/local_env.R; también desde procesos/_params.R).
# En Python y R una variable del entorno manda sobre el archivo.
#
# Criterio: si falta una variable de destino (disco, servidor), el script
# lo dice y no hace nada; nunca cae en una ruta de otro equipo. Las rutas
# relativas se entienden desde la raíz del proyecto.

# --- Web servida en casa --------------------------------------------------
# procesos/90_mantener/arrancar_systemd.sh (unidades realidad-web-*); sin
# valor usa los de aquí. monitor.py solo escucha en WEB_IP_LAN, WEB_IP_WG y
# 127.0.0.1, y solo responde al navegador desde la web de WEB_PUERTO.
# 40_publicar/tarjetas_generar.sh captura la web en WEB_IP_LAN:WEB_PUERTO.
WEB_IP_LAN="127.0.0.1"   # dirección de la web local (realidad-web)
WEB_IP_WG=""             # segunda dirección (p. ej. una VPN); vacía = no
                         # se sirve
WEB_PUERTO="8000"        # puerto de la web local
BETA_IP="127.0.0.1"      # web completa sin filtrar (realidad-web-beta)
BETA_PUERTO="8001"
ETIQUETAR_PUERTO="8002"  # panel de etiquetado (30_analizar/etiquetar.py)

# --- Monitor ----------------------------------------------------------------
# monitor.py escucha en su puerto y vigia.py lo consulta; vacío =
# http://127.0.0.1:8003
MONITOR_URL="http://127.0.0.1:8003"
# Lo que consulta monitor.py, cada cosa solo si tiene valor:
GCS_BUCKET=""            # bucket de Google (sin gs://) con pendiente/ y
                         # hecho/ de la transcripción en la nube; también
                         # crear_vm.sh y continuo.sh (vacío allí =
                         # <proyecto de gcloud>-transcribir)
GCP_ZONAS=""             # zonas de Google Cloud, por preferencia, para la
                         # máquina de transcripción (20_transcribir/nube/
                         # crear_vm.sh); solo de la UE: crear_vm.sh rechaza
                         # otras. Vacía = no se crea ninguna máquina
NUBE_MAQUINAS=""         # máquinas que mantiene nube/continuo.sh (según la
                         # cuota de GPU); vacía = 1. Qué canales van
                         # primero o fuera: modelo/medios/nube.csv
GCP_CUENTA=""            # cuenta de servicio de esa máquina (vacía =
                         # transcriptor): solo el bucket, hf_token y métricas
VAST_SSH_KEY=""          # RUTA (no la clave) de la clave SSH para vast.ai;
                         # vacía = ~/.ssh/vast_realidad. La clave de la API,
                         # VAST_AI_API_KEY, va en $REALIDAD_PRIVADO/.env
AWS_REGION=""            # región de AWS para listar máquinas y gasto
                         # (una de la UE, p. ej. eu-central-1)
CLAUDE_SESIONES=""       # carpeta con los .jsonl de sesiones de Claude
                         # Code, para las horas de trabajo (admite ~)

# --- Servidor de la web pública ---------------------------------------------
# Alias ssh (~/.ssh/config) del servidor: publicar_minipc.sh, vigia.py,
# prensa_local.sh y procesos/90_mantener/minipc/ (estado.sh, que lee el
# monitor, archivo_audio.py y traer_audio.sh). Vacío = no se sube, no se
# vigila, no se archiva ni se descarga allí (cada script lo dice y sale).
MINIPC_SSH=""
MINIPC_SITIO=""          # carpeta de la web pública en ese servidor
MINIPC_BETA=""           # carpeta de la web completa en ese servidor
MINIPC_ARCHIVO=""        # carpeta del audio archivado (relativa al home
                         # remoto); vacía = archivo_realidad/MEDIOS
MINIPC_TRABAJOS=""       # carpeta de trabajos (relativa al home remoto)
                         # que lee minipc/estado.sh; vacía = trabajos

# --- Verificador local -----------------------------------------------------
# procesos/30_analizar/verificador.py (unidad realidad-verificador), solo en
# 127.0.0.1; lo consultan 20_transcribir/directo_vivo.py y R/verificador_lote.R.
VERIFICADOR_PUERTO="8006"

# --- Propuestas de visitantes ----------------------------------------------
# procesos/80_atender/peticiones.py (unidad realidad-peticiones): recibe en
# WEB_IP_LAN y 127.0.0.1; el panel, en 127.0.0.1, WEB_IP_LAN y WEB_IP_WG
# (fuera de 127.0.0.1 pide clave). Solo acepta envíos de la web (WEB_PUERTO)
# servida desde esas direcciones o desde MINIPC_IP.
PETICIONES_PUERTO="8004"        # recepción de propuestas
PETICIONES_PANEL_PUERTO="8005"  # panel de revisión
MINIPC_IP=""                    # IP del servidor de la web en la red de
                                # casa; vacía = sus páginas no envían

# --- Demo del repositorio ---------------------------------------------------
# demo estática antigua (99_archivo/40_publicar/demo_muestra.py, archivada):
# cuenta propia (@usuario) cuya ficha de
# SOCIAL-LAB entra en la demo, por transparencia; vacía = ningún perfil.
# Términos que la demo no debe contener (cuentas de terceros…): uno por
# línea en $REALIDAD_PRIVADO/demo/vetados.txt (demo_construir.sh, archivado).
DEMO_CUENTA=""

# --- Respaldo de la base ----------------------------------------------------
# procesos/90_mantener/respaldo_bd.sh (cron diario y «si_toca» cada hora).
# Cada carpeta de destino necesita un archivo .realidad_respaldo (vacío
# vale): sin él no se escribe ni se rota allí.
RESPALDO_DEST=""         # carpeta del respaldo (otro disco); vacía = no
                         # se respalda (lo anota y sale con código 3)
RESPALDO_MONTAJE=""      # punto de montaje que debe estar montado (si el
                         # destino es un disco de red); vacío = solo se
                         # comprueba que exista RESPALDO_DEST
RESPALDO_DRIVE=""        # tercera copia de la diaria (p. ej. una carpeta
                         # sincronizada con la nube); vacía = no se hace

# --- Aligerado del disco de trabajo -----------------------------------------
# procesos/90_mantener/aligerar.R (cron semanal): mueve audio ya transcrito
# a otro disco y deja enlaces.
ALIGERAR_DEST=""         # carpeta de los lotes; vacía = no se mueve nada
                         # («traer» y «--simular» funcionan igual)
ALIGERAR_MONTAJE=""      # punto de montaje que debe estar montado; vacío
                         # = solo se comprueba que exista ALIGERAR_DEST
