-- =============================================================================
-- 006_vistas_publicas.sql  —  Datos oficiales estructurados publicables
--
-- Además de las declaraciones verificadas, la web muestra datos oficiales
-- estructurados (no afirmaciones): cargos y pertenencias con fechas, y la
-- lista de intervenciones con su vídeo y su página del Diario de Sesiones.
-- El texto extraído de las intervenciones NO se publica: es materia prima
-- para seleccionar declaraciones, que sí pasan por verificación.
-- =============================================================================

CREATE VIEW v_publico_vinculo AS
SELECT v.ente_a, v.ente_b, v.tipo, v.desde, v.hasta, v.detalle,
       f.url_original AS fuente_url
FROM ente_vinculo v
LEFT JOIN fuente f ON f.id = v.fuente_id;

CREATE VIEW v_publico_intervencion AS
SELECT x.id, x.hablante_id, x.sesion, x.organo, x.cargo, x.hora_inicio,
       x.url_video, f.url_original || '#page=' || x.pagina AS url_pdf,
       (SELECT ii.objeto_iniciativa FROM intervencion_iniciativa ii
        WHERE ii.intervencion_id = x.id ORDER BY ii.num_expediente LIMIT 1) AS asunto,
       (SELECT COUNT(*) FROM intervencion_iniciativa ii
        WHERE ii.intervencion_id = x.id) AS n_iniciativas
FROM intervencion x
JOIN fuente f ON f.id = x.fuente_id;
