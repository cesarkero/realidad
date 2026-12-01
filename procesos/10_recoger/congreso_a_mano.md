# Congreso: descarga a mano (solo si bloquea la automática)

El proyecto se presenta con su firma (`realidad-proyecto/0.1 (investigacion)`)
y no se hace pasar por navegador. Si el Congreso responde 403 (en el registro
`data/registros/medios/registro.log`: «Congreso (…): HTTP 403»), los datos
abiertos se bajan con el navegador y se dejan, con el nombre que les da la
web, en `fuentes/CONGRESO/manual/`. La siguiente lectura diaria los carga
(`congreso_manual_cargar()`, llamado por `congreso_actualizar()`); también a
mano: `Rscript -e 'devtools::load_all(); con <- db_conectar();
congreso_manual_cargar(con)'`.

| Qué | Dónde se baja | Archivo |
|---|---|---|
| Diputados | https://www.congreso.es/es/opendata/diputados | `DiputadosActivos__*.json`, `DiputadosDeBaja__*.json` |
| Intervenciones | https://www.congreso.es/es/opendata/intervenciones | `IntervencionesCronologicamente__*.json` |
| Iniciativas | https://www.congreso.es/es/opendata/iniciativas | `ProyectosDeLey__*.json`, `ProposicionesDeLey__*.json` |
| Votaciones | https://www.congreso.es/es/opendata/votaciones (elegir el día) | cada `VOT_*.json`, o el .zip del día |

Lo que no reconoce se queda en `manual/` y lo dice el registro. Cada archivo
se archiva en la carpeta de su conjunto con su sha256, como la descarga
automática.
