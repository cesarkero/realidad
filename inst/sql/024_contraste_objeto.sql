-- =============================================================================
-- 024_contraste_objeto.sql  —  Anuncio comparado solo con la votación de su objeto
--
-- Un anuncio («votaremos a favor de esta ley») se refiere a un objeto: la
-- iniciativa entera (votación de conjunto, dictamen, proposición no de ley,
-- moción, toma en consideración, convalidación) o las enmiendas a la
-- totalidad. Ya no se compara con todas las votaciones del día (enmiendas
-- parciales de otros grupos, puntos…), solo con las de ese objeto.
--
-- Columnas nuevas:
--   objeto   conjunto | totalidad (NULL si no se puede saber)
--   motivo   por qué no se puede determinar (queda en el limbo)
--
-- resultado añade:
--   indeterminado  el anuncio no permite saber con qué votación compararlo,
--                  o hay una razón para no darlo por bueno (transaccional,
--                  voto distinto del de su propio grupo…). Ver `motivo`.
--
-- La tabla se rehace porque SQLite no deja cambiar un CHECK.
-- =============================================================================

CREATE TABLE contraste_candidato_n (
    id               TEXT PRIMARY KEY,
    tipo             TEXT NOT NULL CHECK (tipo IN ('anunciado_votado')),
    intervencion_id  TEXT NOT NULL REFERENCES intervencion(id),
    hablante_id      TEXT NOT NULL REFERENCES ente(id),
    num_expediente   TEXT NOT NULL,
    fase             TEXT,
    frase            TEXT NOT NULL,
    regla            TEXT NOT NULL,
    anunciado        TEXT NOT NULL CHECK (anunciado IN ('Sí', 'No', 'Abstención')),
    objeto           TEXT CHECK (objeto IN ('conjunto', 'totalidad')),
    votacion_ids     TEXT NOT NULL,
    votos            TEXT NOT NULL,
    posiciones_grupo TEXT,
    resultado        TEXT NOT NULL CHECK (resultado IN ('coherente', 'distinto', 'mixto', 'sin_voto', 'indeterminado')),
    motivo           TEXT,
    version_reglas   TEXT NOT NULL,
    estado           TEXT NOT NULL DEFAULT 'pendiente' CHECK (estado IN ('pendiente', 'convertida', 'descartada')),
    declaracion_id   TEXT REFERENCES declaracion(id),
    relacion_id      TEXT REFERENCES relacion(id),
    revisado_por     TEXT,
    revisado_en      TEXT,
    creado_en        TEXT NOT NULL,
    UNIQUE (intervencion_id, frase)
);

INSERT INTO contraste_candidato_n (id, tipo, intervencion_id, hablante_id, num_expediente, fase, frase, regla,
    anunciado, votacion_ids, votos, posiciones_grupo, resultado, version_reglas, estado, declaracion_id,
    relacion_id, revisado_por, revisado_en, creado_en)
SELECT id, tipo, intervencion_id, hablante_id, num_expediente, fase, frase, regla, anunciado, votacion_ids,
    votos, posiciones_grupo, resultado, version_reglas, estado, declaracion_id, relacion_id, revisado_por,
    revisado_en, creado_en
FROM contraste_candidato;

DROP TABLE contraste_candidato;
ALTER TABLE contraste_candidato_n RENAME TO contraste_candidato;

CREATE INDEX idx_contraste_hablante  ON contraste_candidato(hablante_id);
CREATE INDEX idx_contraste_resultado ON contraste_candidato(resultado, estado);
