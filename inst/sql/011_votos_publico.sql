-- =============================================================================
-- 011_votos_publico.sql  —  Votaciones publicables y posición de cada grupo
--
-- Las votaciones nominales son datos oficiales estructurados (como los
-- cargos): se publican sin pasar por verificación.
--
-- v_posicion_grupo: para cada votación y grupo, el voto mayoritario entre
-- los miembros que votan (Sí, No o Abstención). Si hay empate en cabeza no
-- hay posición. El Grupo Mixto (GMx) reúne partidos distintos y no tiene
-- posición de grupo; tampoco los votos sin grupo.
-- =============================================================================

CREATE VIEW v_posicion_grupo AS
SELECT votacion_id, grupo, voto AS posicion, n AS votos_posicion
FROM (
    SELECT votacion_id, grupo, voto, n,
           ROW_NUMBER() OVER (PARTITION BY votacion_id, grupo ORDER BY n DESC) AS rk,
           LEAD(n)      OVER (PARTITION BY votacion_id, grupo ORDER BY n DESC) AS n2
    FROM (SELECT votacion_id, grupo, voto, COUNT(*) AS n
          FROM voto
          WHERE voto <> 'No vota' AND grupo IS NOT NULL AND grupo NOT IN ('', 'GMx')
          GROUP BY votacion_id, grupo, voto) c
) r
WHERE rk = 1 AND (n2 IS NULL OR n > n2);

CREATE VIEW v_publico_votacion AS
SELECT x.id, x.legislatura, x.sesion, x.numero, x.fecha, x.titulo, x.texto_expediente,
       x.titulo_subgrupo, x.texto_subgrupo, x.asentimiento, x.presentes,
       x.a_favor, x.en_contra, x.abstenciones, x.no_votan,
       f.url_original AS fuente_url
FROM votacion x
JOIN fuente f ON f.id = x.fuente_id;

CREATE VIEW v_publico_voto AS
SELECT v.votacion_id, v.ente_id, v.grupo, v.voto, p.posicion AS posicion_grupo
FROM voto v
LEFT JOIN v_posicion_grupo p ON p.votacion_id = v.votacion_id AND p.grupo = v.grupo
WHERE v.ente_id IS NOT NULL;
