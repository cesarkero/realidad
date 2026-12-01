-- =============================================================================
-- 012_contraste_candidato.sql  —  Candidatas de contraste generadas por reglas
--
-- Primera fuente sistemática: ANUNCIADO vs VOTADO. En el debate de una
-- iniciativa el orador anuncia el voto («votaremos en contra»); la votación
-- nominal de esa iniciativa dice qué votó. Ambas mitades son documento
-- oficial. Las reglas están en modelo/contraste/*.csv (sin modelos de
-- lenguaje).
--
-- Una fila por anuncio detectado, sea coherente o no: el conjunto completo es
-- el corpus sistemático (denominador) del índice de coherencia. Nada de aquí
-- se publica: una persona convierte las filas en declaración + relación,
-- que siguen su propia verificación.
--
-- resultado:
--   coherente  el voto de la persona coincide con lo anunciado en todas las
--              votaciones de la iniciativa
--   distinto   no coincide en ninguna
--   mixto      coincide en unas sí y en otras no (puntos, enmiendas…)
--   sin_voto   la persona no votó o no consta su voto
-- =============================================================================

CREATE TABLE contraste_candidato (
    id               TEXT PRIMARY KEY,
    tipo             TEXT NOT NULL CHECK (tipo IN ('anunciado_votado')),
    intervencion_id  TEXT NOT NULL REFERENCES intervencion(id),
    hablante_id      TEXT NOT NULL REFERENCES ente(id),
    num_expediente   TEXT NOT NULL,
    fase             TEXT,
    frase            TEXT NOT NULL,
    regla            TEXT NOT NULL,
    anunciado        TEXT NOT NULL CHECK (anunciado IN ('Sí', 'No', 'Abstención')),
    votacion_ids     TEXT NOT NULL,
    votos            TEXT NOT NULL,
    posiciones_grupo TEXT,
    resultado        TEXT NOT NULL CHECK (resultado IN ('coherente', 'distinto', 'mixto', 'sin_voto')),
    version_reglas   TEXT NOT NULL,
    estado           TEXT NOT NULL DEFAULT 'pendiente' CHECK (estado IN ('pendiente', 'convertida', 'descartada')),
    declaracion_id   TEXT REFERENCES declaracion(id),
    relacion_id      TEXT REFERENCES relacion(id),
    revisado_por     TEXT,
    revisado_en      TEXT,
    creado_en        TEXT NOT NULL,
    UNIQUE (intervencion_id, frase)
);

CREATE INDEX idx_contraste_hablante  ON contraste_candidato(hablante_id);
CREATE INDEX idx_contraste_resultado ON contraste_candidato(resultado, estado);
