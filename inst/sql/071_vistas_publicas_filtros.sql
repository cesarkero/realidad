-- =============================================================================
-- 071_vistas_publicas_filtros.sql — asistente:claude por delegación del
-- principal, 2026-11-30 (revisión jurídica 18, notas/plan_juridico.md).
-- Solo vistas: ninguna fila cambia.
--   v_publico_vinculo: lista blanca de tipos (cargo, diputado, electo_por,
--     miembro_grupo, senador). Un parentesco u otro tipo que entre en
--     ente_vinculo no sale nunca por esta vista.
--   v_publico_imagen: fuera las fotos con licencia de atribución (CC BY,
--     CC BY-SA, «Attribution», GFDL) sin autor; licencia_url deducida de la
--     licencia cuando falta (plantillas de Commons y marca de dominio
--     público de Creative Commons).
-- Deshacer: volver a crear v_publico_vinculo como en 006_vistas_publicas.sql
-- y v_publico_imagen como en 009_wikidata_ficha.sql.
-- =============================================================================
DROP VIEW IF EXISTS v_publico_vinculo;
CREATE VIEW v_publico_vinculo AS
SELECT v.ente_a, v.ente_b, v.tipo, v.desde, v.hasta, v.detalle,
       f.url_original AS fuente_url
FROM ente_vinculo v
LEFT JOIN fuente f ON f.id = v.fuente_id
WHERE v.tipo IN ('cargo', 'diputado', 'electo_por', 'miembro_grupo',
                 'senador');
DROP VIEW IF EXISTS v_publico_imagen;
CREATE VIEW v_publico_imagen AS
SELECT e.id AS ente_id, i.qid, i.url_miniatura, i.url_pagina, i.autor,
       i.licencia,
       CASE
           WHEN i.licencia_url IS NOT NULL AND i.licencia_url <> ''
               THEN i.licencia_url
           WHEN i.licencia = 'Attribution'
               THEN 'https://commons.wikimedia.org/wiki/Template:Attribution'
           WHEN i.licencia IN ('Public domain', 'PDM-owner')
               THEN 'https://creativecommons.org/publicdomain/mark/1.0/'
           WHEN i.licencia = 'Copyrighted free use'
               THEN 'https://commons.wikimedia.org/wiki/Template:Copyrighted_free_use'
           ELSE i.licencia_url
       END AS licencia_url
FROM wd_imagen i JOIN ente e ON e.wikidata_qid = i.qid
WHERE NOT ((i.licencia LIKE 'CC BY%' OR i.licencia IN ('Attribution', 'GFDL'))
           AND (i.autor IS NULL OR trim(i.autor) = ''));
