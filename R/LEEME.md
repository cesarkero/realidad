# R/ · el paquete `realidad`

Aquí está la lógica: conectores a fuentes, análisis y exportadores a la web. Los scripts de `procesos/` solo llaman a estas funciones.

- Se carga con `devtools::load_all()`.
- Los archivos se agrupan por prefijo: `contraste_*` (contraste de cifras con series oficiales), `programas_*`, `promesas_*`, `conector_*`, `relativo_*`, `cooperacion_*`, `botlab_*` (SOCIAL-LAB)…
- La documentación de cada función está en `man/` (roxygen).
- **Cuidado:** no edites en el sitio un archivo mientras corre un Rscript. Cópialo, edítalo y muévelo.

## Funciones que se usan a mano

Ningún proceso las llama: se lanzan desde la consola cuando hace falta. **Toda función que haya construido algo que sigue en la web se queda**, aunque solo se usara una vez (regla del usuario, 2026-11-25); solo se archiva lo obsoleto o lo retirado. No son código muerto (revisiones del 2026-11-25, `notas/plan_repositorio.md`, y del 2026-11-30, `notas/plan_limpieza.md`). Las que escriben en la base funcionan en seco por defecto o se pueden deshacer.

| Para qué | Funciones |
|---|---|
| Reaplicar una regla tras cambiarla | `congreso_cabecera_reenlazar`, `medios_tipos_recalcular`, `medios_menciones_recalcular`, `trayectoria_encabezados`, `afirmaciones_a_hecho`, `afirmaciones_excepciones`, `programas_reextraer`, `programas_tipar_faltantes`, `votacion_iniciativas`, `alias_serie_construir`, `cita_organismo_detectar`, `idioma_cribado`, `parentescos_documentar` |
| Deshacer o retirar | `afirmaciones_partir_deshacer`, `afirmaciones_limpiar_deshacer`, `retirar_contraste` |
| Verificación por una persona | `afirmacion_verificar`, `falsedad_alta` |
| Contrastes puntuales (sus resultados están en la base con la regla de autor) | `.cc_ree_balance` (interna), `hechos_votacion`, `hechos_decretos_vivienda`, `hechos_sin_fuente`, `periodo_escribir`, `prensa_contrastar`, `prensa_hecho_contrastar`, `fuente_citada_escribir`, `contraste_lideramos`, `programas_votos`, `contrastes_macro`, `contraste_api_aplicar` |
| Consultas de consola (no escriben) | `contraste_api_plan`, `alias_serie_buscar`, `periodo_ventanas`, `relativo_territorios`, `voz_invitada` |
| Medir el techo, calibrar y auditar | `promesa_tipo_techo`, `promesa_tipo_banco`, `promesa_indicador`, `promesa_tipo_evaluar`, `promesas_desenlace_banco`, `programas_auditar`, `programas_auditar_paginas`, `listas_calidad`, `datos_personales_cobertura`, `estudios_cobertura`, `titulos_resumen` |
| Cargas y descargas puntuales | `casareal_cargar_db`, `casareal_discursos`, `bluesky_perfiles`, `cnmv_participaciones`, `boe_2a_titulos`, `programas_archivar_pe`, `programas_ocr`, `trayectoria_cargar_pagina`, `senado_cargar_trayectoria`, `acervo_comprobar`, `coop_crs_resumir`, `coop_paci_resumir`, `listas_marcas_tabla`, `coop_fuentes_registrar`, `x_registro_desde_archivo`, `activos_cargar`, `.pm_boe_prefetch` (interna; caché del BOE de vínculos), `intereses_descargar`, `interior_irregulares_cargar`, `cis_descubrir`, `cis_cargar`, `local_cargar_manual`, `hacienda_oficial_descargar`, `hacienda_oficial_registrar`, `serie_conprel`, `serie_egsp`, `serie_irpf_municipios`, `muni_electos_enlazar`, `muni_electos_cargar`, `wikidata_ficha_cargar`, `wikidata_imagenes_respaldar`, `fichas_personales_actualizar`, `titulos_boe`, `titulos_persona`, `estudios_centros`, `resultados_2023_generar` |
| Tablas y extractos locales de Wikidata (los leen otras funciones) | `wikidata_tablas`, `municipios_es`, `perfil_mediatico_wikidata`, `fuentes_wd` |
| Exportadores que se lanzan a mano (su JSON sigue en `web/datos/`) | `cotejo_exportar`, `retribuciones_exportar` |
| Propuestas para revisar | `colaboradores_proponer`, `colaboradores_fijos_proponer`, `presentadores_proponer`, `wikidata_proponer_fecha`, `entes_duplicados_grafia`, `parentescos_empresas_lista` |
| Versiones antiguas de una regla, que respaldan datos que siguen en la base | `wikidata_regla_enlace_v2`, `wikidata_regla_enlace_v3`, `wikidata_regla_p39`, `wikidata_regla_legislaturas_v2` |
| Pendiente de enchufar | `hemiciclo_plano_a_dibujo` (asiento a asiento de la XVI, cuando exista el plano) |
| BORME (publicado el 26-11; se lanzan a mano) | `borme_leer`, `borme_diputados`, `borme_cruzar`, `borme_cargo_tipo` (`R/borme.R`) |

Lo que de verdad no se usa se archiva en `procesos/99_archivo/R/`, con el archivo y las líneas de donde sale.
