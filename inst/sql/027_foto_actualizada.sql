-- =============================================================================
-- 027_foto_actualizada.sql  —  Fecha de la última actualización de cada foto
--
-- El aviso legal del Congreso pide mencionar la fecha de la última
-- actualización de lo que se reutiliza. Es la cabecera Last-Modified que da
-- el servidor de la foto (NULL si no la da); capturado_en es cuándo la
-- descargamos nosotros.
-- =============================================================================

ALTER TABLE persona_foto ADD COLUMN actualizado_fuente TEXT;

DROP VIEW v_publico_foto_oficial;
CREATE VIEW v_publico_foto_oficial AS
SELECT ente_id, sistema, clave, url, url_pagina, autor, condiciones, condiciones_url,
       ruta_local, sha256, capturado_en, actualizado_fuente FROM (
    SELECT f.*, ROW_NUMBER() OVER (PARTITION BY ente_id ORDER BY
               CASE sistema WHEN 'congreso' THEN 0 ELSE 1 END, clave DESC) AS rk
    FROM persona_foto f
    WHERE reutilizacion = 'permitida' AND ruta_local IS NOT NULL)
WHERE rk = 1;
