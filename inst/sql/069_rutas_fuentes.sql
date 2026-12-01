-- 069 · Las fuentes archivadas pasan de data-raw/ a fuentes/ (2026-11-24, reorganización aprobada por el usuario).
-- Se actualizan solo las columnas que guardan rutas de archivo, sean absolutas (…/realidad/data-raw/…) o relativas (data-raw/…).
-- No se reescriben el historial ni las notas de texto: para esas rutas queda el enlace de compatibilidad data-raw -> fuentes.
UPDATE boe_sumario_dia SET ruta = replace(ruta, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta LIKE '%/realidad/data-raw/%';
UPDATE boe_sumario_dia SET ruta = 'fuentes/' || substr(ruta, 10) WHERE ruta LIKE 'data-raw/%';
UPDATE columna SET ruta_xml = replace(ruta_xml, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_xml LIKE '%/realidad/data-raw/%';
UPDATE columna SET ruta_xml = 'fuentes/' || substr(ruta_xml, 10) WHERE ruta_xml LIKE 'data-raw/%';
UPDATE consulta_api SET ruta_json = replace(ruta_json, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_json LIKE '%/realidad/data-raw/%';
UPDATE consulta_api SET ruta_json = 'fuentes/' || substr(ruta_json, 10) WHERE ruta_json LIKE 'data-raw/%';
UPDATE cotejo_transcripcion SET ruta_audio = replace(ruta_audio, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_audio LIKE '%/realidad/data-raw/%';
UPDATE cotejo_transcripcion SET ruta_audio = 'fuentes/' || substr(ruta_audio, 10) WHERE ruta_audio LIKE 'data-raw/%';
UPDATE cotejo_transcripcion SET ruta_auto = replace(ruta_auto, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_auto LIKE '%/realidad/data-raw/%';
UPDATE cotejo_transcripcion SET ruta_auto = 'fuentes/' || substr(ruta_auto, 10) WHERE ruta_auto LIKE 'data-raw/%';
UPDATE cotejo_transcripcion SET ruta_json = replace(ruta_json, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_json LIKE '%/realidad/data-raw/%';
UPDATE cotejo_transcripcion SET ruta_json = 'fuentes/' || substr(ruta_json, 10) WHERE ruta_json LIKE 'data-raw/%';
UPDATE fuente SET ruta_archivo = replace(ruta_archivo, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_archivo LIKE '%/realidad/data-raw/%';
UPDATE fuente SET ruta_archivo = 'fuentes/' || substr(ruta_archivo, 10) WHERE ruta_archivo LIKE 'data-raw/%';
UPDATE interes_declaracion SET ruta = replace(ruta, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta LIKE '%/realidad/data-raw/%';
UPDATE interes_declaracion SET ruta = 'fuentes/' || substr(ruta, 10) WHERE ruta LIKE 'data-raw/%';
UPDATE obra SET ruta_xml = replace(ruta_xml, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_xml LIKE '%/realidad/data-raw/%';
UPDATE obra SET ruta_xml = 'fuentes/' || substr(ruta_xml, 10) WHERE ruta_xml LIKE 'data-raw/%';
UPDATE parentesco SET archivo = replace(archivo, '/realidad/data-raw/', '/realidad/fuentes/') WHERE archivo LIKE '%/realidad/data-raw/%';
UPDATE parentesco SET archivo = 'fuentes/' || substr(archivo, 10) WHERE archivo LIKE 'data-raw/%';
UPDATE perfil_foto SET ruta_json = replace(ruta_json, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_json LIKE '%/realidad/data-raw/%';
UPDATE perfil_foto SET ruta_json = 'fuentes/' || substr(ruta_json, 10) WHERE ruta_json LIKE 'data-raw/%';
UPDATE persona_foto SET ruta_local = replace(ruta_local, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_local LIKE '%/realidad/data-raw/%';
UPDATE persona_foto SET ruta_local = 'fuentes/' || substr(ruta_local, 10) WHERE ruta_local LIKE 'data-raw/%';
UPDATE persona_fuente SET archivo = replace(archivo, '/realidad/data-raw/', '/realidad/fuentes/') WHERE archivo LIKE '%/realidad/data-raw/%';
UPDATE persona_fuente SET archivo = 'fuentes/' || substr(archivo, 10) WHERE archivo LIKE 'data-raw/%';
UPDATE publicacion SET ruta_json = replace(ruta_json, '/realidad/data-raw/', '/realidad/fuentes/') WHERE ruta_json LIKE '%/realidad/data-raw/%';
UPDATE publicacion SET ruta_json = 'fuentes/' || substr(ruta_json, 10) WHERE ruta_json LIKE 'data-raw/%';
