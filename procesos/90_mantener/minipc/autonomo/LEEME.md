# Mini PC autónomo, fase 1 (aprobada 2026-11-28)

Propuesta y fases: `notas/plan_minipc.md`. Instalación del mini PC: `../LEEME.md`.
Principio: **nada propio en el mini PC**. Todo el código es el del repositorio
(funciones `minipc_*` de `R/minipc_bandeja.R` y lanzadores de `tareas/`),
desplegado con `rsync`. Lo único específico del mini PC es la programación
(`systemd/`) y esta configuración, también versionadas aquí.

## Esquema

Fase 1 (bandeja) y fase 2 (puerta y caja, 2026-11-28). El mini PC solo lee
`publicado.txt` del sitio y solo escribe `datos/minipc/novedades.json` (2026-11-29).

```mermaid
flowchart LR
  subgraph P["PC principal (clave, base, GPU)"]
    R[repositorio] -->|desplegar.sh: rsync con filtro.txt| C
    BD[(realidad.sqlite)]
    PRIV[/"$REALIDAD_PRIVADO, .env"/]
    PUB[publicar_minipc.sh] -->|"cada hora: sitio + publicado.txt (UTC)"| W
    REC[recoger.sh] -->|"en seco: lista y verifica"| ST[data/minipc/bandeja/]
    ST -.->|"unión: SIN ACTIVAR (decide el principal)"| BD
    IMP[importar_caja.sh] -->|"seco: entra / en_base / repetida"| CL[data/minipc/caja/]
    CL -->|"--aplicar, al encender (arrancar_systemd.sh), antes de la cola"| DB[(realidad.sqlite: pieza)]
    CL -.->|"escritura real: SIN ACTIVAR"| BD
  end
  subgraph M["Mini PC (WSL2, CPU, systemd --user)"]
    W[("sitio: datos/publicado.txt, solo lectura")]
    C[~/autonomo/codigo]
    T["timers: feeds cada hora a :41, pruebas dom 05:30"] --> G{"minipc_puerta():<br/>publicado hace más de 2 h?"}
    W --> G
    G -->|"no: PC encendido, sale sin leer"| REG[caja/registro.tsv]
    G -->|"sí: PC apagado"| C
    C -->|"minipc_caja_feeds()"| CJ["~/autonomo/caja/tanda/<br/>items, manifiesto, SHA256SUMS, LISTO"]
    C -->|"minipc_pruebas_paquete()"| B[~/autonomo/bandeja/lote/]
  end
  Internet((webs públicas)) -->|"robots, pausas, UA"| C
  B -->|"ssh + rsync -z (solo lotes con LISTO)"| REC
  CJ -->|"ssh + rsync -z (solo tandas con LISTO)"| IMP
  PRIV x--x|nunca sale| M
  BD x--x|nunca sale| M
```

## Qué corre dónde y cuándo
| Dónde | Qué | Cuándo |
|---|---|---|
| Mini PC | `realidad-auto-feeds`: **puerta** `minipc_puerta()` (lee `datos/publicado.txt` del sitio; falta, ilegible o futura = «encendido»; más de 2 h = «apagado»). Encendido: no lee nada y lo registra en `caja/registro.tsv`. Apagado: `minipc_caja_feeds()` llama a `minipc_feeds_comprobar()`, que envuelve `.fr_cliente()`/`.fr_robots_ok()` (robots, pausa, registro) y `.feed_items()` (la lectura de `medios_descubrir()`) sobre los canales activos de `modelo/medios/canales.csv`, sin YouTube ni X; para al primer 403/429. Deja en la **caja** solo los ítems nuevos (URL que la caja no tiene y publicados desde 1 h antes de la última publicación; sin fecha, también), uno CSV por canal | cada hora a :41 (aleatorio hasta +2 min; el PC de trabajo publica hacia el :11; `Persistent`: si estaba apagado, al arrancar; una sola pasada a la vez: servicio oneshot más `flock -n`; el registro crece 24 líneas al día, ~2 KB) |
| Mini PC | `realidad-auto-pruebas`: `minipc_pruebas_paquete()` (tests del paquete sobre la copia, sin base) | domingos 05:30 |
| Principal | `desplegar.sh`, `recoger.sh`, `verificar_copia.sh` | a mano (la recogida, enlazable al arranque: `systemd/realidad-minipc-recoger.service.ejemplo`, sin activar) |

Los dos corren con `nice 10`, `CPUWeight=20`, I/O inactivo y `flock`. Parada: `touch ~/trabajos/PARAR` en el mini PC.

## Qué viaja
- **Principal a mini PC (vía SSH, rsync):** solo código y reglas, con la lista blanca `filtro.txt` (R/, inst/, tests/, modelo/, procesos/ menos privados). `desplegar.sh` hace antes una pasada en seco y aborta si saldría algo con aspecto de `.env`, clave, base, `PETICIONES`, o un enlace a `$REALIDAD_PRIVADO`. Sello `~/autonomo/codigo/VERSION_CODIGO`.
- **Mini PC a principal (SSH, `rsync -z`):** lotes de la bandeja con marca `LISTO`.
- **Nunca sale de este PC:** `.env` y claves, `$REALIDAD_PRIVADO` (PETICIONES, retiradas), la base y sus copias, `data/`, `fuentes/`, `web/`, `notas/`, credenciales de WireGuard o DuckDNS.

## Bandeja de entrega
`~/autonomo/bandeja/<AAAA-MM-DDTHHMMSS>_<tarea>/` con los archivos, `manifiesto.tsv` (archivo, sha256, origen URL, fecha, proceso-versión, código, autoría `minipc:<tarea>` o `regla:<nombre>-vN`), `SHA256SUMS` y, la última, `LISTO`. Nada escribe en la base. Los lotes de feeds llevan `items/<canal>.csv`, `feeds_estado.csv` y `red/registro_peticiones.csv`.

## Caja (fase 2)
`~/autonomo/caja/<AAAA-MM-DDTHHMMSS>_feeds_comprobar/`: misma estructura que la bandeja (`items/`, `manifiesto.tsv`, `SHA256SUMS`, `LISTO` la última) más `caja/registro.tsv` (solo añadir: hora, estado, detalle). Solo añadir: cada tanda salta las URL de las tandas anteriores, así que no se repite nada. Un corte deja una tanda sin `LISTO`: nadie la recoge y la ejecución siguiente la borra (bajo `flock`) y vuelve a leerla. 

`importar_caja.sh` (en este PC) trae las tandas con `LISTO` a `data/minipc/caja/`, verifica y clasifica cada URL con `minipc_caja_importar_seco()`: `entra`, `en_base` (ya en `pieza.url`) o `repetida` (ya venía en otra tanda). Sin argumentos, **en seco** (base en solo lectura). Con `--aplicar` (2026-11-28) escribe con `minipc_caja_importar()`, la misma `.guardar_piezas()` de los feeds (importar dos veces no duplica), marca `IMPORTADA` y aparta la tanda en el mini PC a `caja/.importadas/`. Lo lanza `arrancar_systemd.sh` al encender el PC, antes de la cola de medios; registro en `data/registros/medios/minipc_caja.log`.

## Recoger (en este PC)
`recoger.sh` trae los lotes nuevos a `data/minipc/bandeja/<lote>/`, verifica sha256 y manifiesto, imprime en seco qué entraría en la base y dónde (los ítems de feeds: tabla `pieza` vía `.guardar_piezas()`; cuenta cuántos serían nuevos leyendo la base en solo lectura, `minipc_items_nuevos()`), y apunta el lote en `_recogidos.txt`. No toca la base ni borra nada en el mini PC. `--solo-listar` no escribe nada. La unión real queda sin activar: cada tarea nueva necesita su regla de destino (`destino_base` en `recoger.sh`).

## Mantenimiento
- Actualizar el mini PC: `desplegar.sh` (o `--seco`). Reinstalar temporizadores: `instalar_minipc.sh`.
- **Comprobar que el mini PC no tiene nada fuera del repositorio:** `verificar_copia.sh` (rsync -n por contenido, con `--delete-excluded`, más lo que haya en `~/autonomo` fuera de `codigo/` y `bandeja/`). Sale con 1 si hay diferencias. Pasarlo tras cada despliegue y de vez en cuando.
- Unidad Linux: el mini PC usa el mismo usuario `realidad` que Caddy (no hay `sudo` para crear otro): el aislamiento es el directorio `~/autonomo` (modo 700), sin acceso a la web ni a claves.
- Dependencias de R en el mini PC: lo del paquete más `SnowballC` en `~/R/x86_64-pc-linux-gnu-library/4.3` (instalado el 2026-11-28 desde CRAN).

## Si Windows reinicia
La tarea programada «WSL realidad» (ver `../LEEME.md`) arranca WSL sin sesión; systemd arranca las unidades `--user` porque está activado el *linger* (`loginctl enable-linger realidad`, 2026-11-28). Los temporizadores son `Persistent`: lo perdido se ejecuta al volver. Comprobar: `ssh minipc 'systemctl --user list-timers'`.

## Deshacer
`instalar_minipc.sh --quitar` (quita temporizadores); `ssh minipc 'rm -rf ~/autonomo; loginctl disable-linger realidad'`; en este PC, borrar `data/minipc/bandeja/`.

## Novedades para AHORA (2026-11-29)
Con el PC apagado, al final de `minipc_caja_feeds()` (solo rama «apagado»), `minipc_novedades_escribir()` deja `/srv/realidad/sitio/datos/minipc/novedades.json`: `{generado, desde (= publicado.txt), items[{titulo, canal, medio, url, publicado_en}]}`, lo más nuevo primero. `medio` = `ente` de `canales.csv` (o el id). Validación al escribir: enlace `https` sin credenciales y con host del dominio (últimos dos niveles) del canal; título sin controles ni etiquetas, 200 caracteres; máximo 60 ítems y 50 KB (recorta los más antiguos); sin fecha o anterior a `desde`, fuera. Escritura atómica (tmp en la misma carpeta + `rename`); justo antes vuelve a consultar `minipc_puerta()` y, si el PC está encendido, no escribe. `publicar_minipc.sh` no sube ni borra `/datos/minipc/`; `importar_caja.sh` la limpia al volver el PC.

```mermaid
flowchart LR
  G{puerta: apagado} --> F[minipc_caja_feeds] --> CJ[caja/tanda]
  CJ --> N[minipc_novedades_escribir]
  N -->|"valida, tmp + puerta otra vez + rename"| J[(sitio/datos/minipc/novedades.json)]
  J --> A[AHORA: bloque aparte]
```

## Aislamiento de las unidades (2026-11-29)
En los `.service`: `NoNewPrivileges`, `PrivateTmp`, `ProtectSystem=strict`, `ProtectHome=read-only` (sin él, en este WSL `strict` deja /home escribible; comprobado), `ReadOnlyPaths=/srv/realidad`, `RestrictAddressFamilies=AF_INET AF_INET6 AF_UNIX`. Escritura permitida: feeds, `~/autonomo/caja` y `datos/minipc`; pruebas, solo `~/autonomo/bandeja`. Comprobado: `touch datos/x` falla (solo lectura), `datos/minipc` y `caja` escriben, `codigo/` y `~` no, AF_PACKET falla. `systemd-analyze --user security`: 9.8 a 8.5 (poco, porque es una unidad de usuario sin privilegios; vale el efecto real, no la nota).
