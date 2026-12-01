# Transcripción en Google Cloud

Apoyo opcional a las GPU locales para recuperar audio atrasado. La nube **solo
transcribe**: la captura, la base de datos y las comprobaciones siguen en el
ordenador del proyecto. Hoy está latente.

## Cómo encaja

```
Ordenador ──audio──▶ <bucket>/pendiente/ ◀── máquina con GPU L4 (spot)
    ▲                                                │ transcribe y separa voces
    └── nube_recoger() ◀── <bucket>/hecho/<fuente>.json y .voces.json ◀──┘
                              token de Hugging Face ◀── Secret Manager (hf_token)
```

- **Bucket** privado, con `codigo/`, `pendiente/`, `reserva/`, `hecho/`,
  `error/` y `registro/`. Nombre: `GCS_BUCKET` o, si falta,
  `<proyecto de gcloud>-transcribir`.
- **Máquina:** `g2-standard-8` (8 CPU, 32 GB, una L4) en modo spot, imagen
  Deep Learning VM, tope de 8 h por arranque y apagado sola al vaciarse
  `pendiente/`.
- **Identidad:** una cuenta de servicio (`GCP_CUENTA`, por defecto
  `transcriptor`) sin clave descargada, con permisos solo sobre el bucket, el
  secreto `hf_token` y la escritura de métricas.

## Scripts

| Script | Qué hace |
|---|---|
| `crear_vm.sh` | Arranca la máquina o la crea en la primera zona de `GCP_ZONAS` con GPU libre. Solo admite zonas de la Unión Europea; una máquina que ya exista fuera de la UE se borra y se crea en la UE |
| `arranque.sh` | Script de arranque de la máquina: instala el entorno (versiones fijas; con la marca `/opt/t/.ok`, una instalación cortada se repite entera), lee el token de Hugging Face del secreto (solo en memoria) y lanza los trabajadores |
| `trabajador.py` | Reserva cada audio en el bucket (sin repetir trabajo entre máquinas), lo transcribe y separa voces |
| `continuo.sh` | Cada 10 min sube audio si queda poco, mantiene encendidas `NUBE_MAQUINAS` máquinas y recoge lo terminado |

Los antiguos `lote.sh` y `lotes.sh` (un lote de principio a fin y lotes encadenados) están en `procesos/99_archivo/20_transcribir/nube/` desde el 2026-11-30.

Qué canales van primero y cuáles no se mandan a la nube:
`modelo/medios/nube.csv` (lo lee `nube_lote_preparar()`, en `R/nube.R`). Los
canales que no son solo castellano quedan fuera siempre
(`modelo/transcripcion/idioma_canal.csv`).

## Uso

- Lanzar: `systemd-run --user --collect --unit=realidad-tarea-nube
  procesos/20_transcribir/nube/continuo.sh 30 25` (tandas de 30 h si quedan
  menos de 25 audios).
- Parar: `touch procesos/20_transcribir/nube/PARAR`. Las máquinas acaban lo que
  tienen y se apagan solas.
- Registro: `data/registros/medios/nube.log` (las líneas «NUBE:» dicen qué se
  subió y qué se cargó).

## Topes y seguridad

- Zonas solo de la UE (`crear_vm.sh` rechaza las demás, no hace nada sin
  `GCP_ZONAS` y no arranca una máquina que ya exista fuera de la UE).
- Como mucho `MAX_ARRANQUES` (6) arranques por máquina y día; al pasarlo,
  `continuo.sh` se para y lo anota.
- 8 h por arranque (`--max-run-duration`) y apagado tras 15 min sin audio.
- El instalador de Ops Agent (métricas de GPU en la consola) solo se ejecuta si
  su sha256 es el revisado.
- Lo que llega de la nube se carga como cualquier transcripción: es candidato
  hasta que lo verifique una persona.

## Lo que hace cada uno

Todo lo que lleva credenciales (instalar y autenticar `gcloud`, crear el
proyecto, la cuenta de servicio, el secreto y las cuotas de GPU) lo hace la
persona responsable en su terminal o en la consola web. Los valores de cada
equipo van en `procesos/local.env.sh` (plantilla documentada:
`procesos/local.env.ejemplo.sh`).
