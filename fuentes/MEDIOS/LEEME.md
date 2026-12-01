<!-- Generado por fuentes_leeme() desde modelo/fuentes/carpetas.csv. No editar a mano. -->

# fuentes/MEDIOS

Audio, transcripciones, subtítulos, listados de episodios y cortes de radio, televisión, podcasts y YouTube, una carpeta por programa o canal.

| | |
|---|---|
| Tipo | Fuente primaria |
| Estado | vivo |
| Código | [`R/medios.R`](../../R/medios.R) · [`R/captura.R`](../../R/captura.R) · [`procesos/20_transcribir/procesar.R`](../../procesos/20_transcribir/procesar.R) · [`procesos/40_publicar/diario.R`](../../procesos/40_publicar/diario.R) |

## Origen

- [YouTube (Data API y RSS de canales)](https://developers.google.com/youtube/v3) · acceso: api|rss
- [RTVE: archivo de programas (RSS)](https://www.rtve.es/play/) · acceso: api
- Podcasts (RSS) · acceso: rss

Los archivos de esta carpeta no se publican en el repositorio. Las descargas se archivan con su sha256, fecha y URL, respetando `robots.txt` y con pausas entre peticiones.
