-- =============================================================================
-- 010_verificacion_auto.sql  —  Niveles de verificación y contexto publicado
--
-- nivel 1: literal comprobado por máquina (verificado_por = 'auto:literal-vN').
--          Solo fragmentos del Diario de Sesiones que pasan todas las
--          comprobaciones fijas de R/verificacion_auto.R y de
--          modelo/verificacion/contexto.csv.
-- nivel 2: revisado por una persona (selección y contexto).
--
-- contexto_antes / contexto_despues: texto literal del mismo turno que rodea
-- al fragmento. Se publica siempre con la declaración, para que quien lee
-- juzgue el contexto sin depender de nadie.
-- comprobacion: resultado de las comprobaciones automáticas ('ok' o los
-- motivos de bloqueo separados por ';').
-- =============================================================================

ALTER TABLE declaracion ADD COLUMN nivel INTEGER CHECK (nivel IS NULL OR nivel IN (1, 2));
ALTER TABLE declaracion ADD COLUMN contexto_antes TEXT;
ALTER TABLE declaracion ADD COLUMN contexto_despues TEXT;
ALTER TABLE declaracion ADD COLUMN comprobacion TEXT;

UPDATE declaracion SET nivel = 2 WHERE estado = 'verificada';

DROP VIEW v_publico_declaracion;

CREATE VIEW v_publico_declaracion AS
SELECT d.id, d.texto_literal, d.t_inicio, d.t_fin, d.pagina,
       d.verificado_en, d.nivel, d.contexto_antes, d.contexto_despues,
       e.id AS hablante_id, e.nombre AS hablante, e.tipo AS hablante_tipo,
       f.id AS fuente_id, f.tipo AS fuente_tipo, f.titulo AS fuente_titulo,
       f.url_original, f.url_wayback, f.fecha_publicacion,
       d.creado_en
FROM declaracion d
JOIN ente e   ON e.id = d.hablante_id
JOIN fuente f ON f.id = d.fuente_id
WHERE d.estado = 'verificada';
