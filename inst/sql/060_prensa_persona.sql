-- 060_prensa_persona.sql  (PROPUESTA 2026-11-12, asistente:claude; no aplicada)
-- Menciones de personas (ente o candidato sin ficha) en titulares/descripciones de medios.
-- Antes: data/verdad/prensa_persona.csv. Ahora la tabla es la fuente y el CSV queda como exportación.
-- La rellena procesos/prensa_persona.py (regla:prensa-persona-v2 + prensa-corroboracion-v2) y se
-- reemplaza entera en cada corrida (derivada, reproducible desde pieza/titulares). Todo «sin verificar».
-- ente_id sin FK a propósito: incluye cand_… (candidatos sin ficha). pieza_id sin FK: prs_/prl_ son titulares sin pieza.
CREATE TABLE prensa_persona (
    ente_id        TEXT NOT NULL,
    pieza_id       TEXT NOT NULL,
    clave          TEXT NOT NULL,                      -- nombre normalizado que casó
    campo          TEXT NOT NULL CHECK (campo IN ('titulo', 'descripcion')),
    contexto       INTEGER NOT NULL DEFAULT 0,         -- 1 si hay cargo/partido/territorio
    medio          TEXT,
    fecha          TEXT,
    titulo         TEXT,
    url            TEXT NOT NULL,
    local          INTEGER NOT NULL DEFAULT 0,         -- prensa local (mini PC)
    titulo_de_url  INTEGER NOT NULL DEFAULT 0,
    corroboracion  TEXT NOT NULL CHECK (corroboracion IN ('ok', 'sin_corroborar', 'error_fuente', 'error_titulo')),
    apoyos         TEXT,                               -- titulo+descripcion+slug+transcripcion…
    tipo           TEXT CHECK (tipo IN ('texto', 'video')),
    regla          TEXT NOT NULL,                      -- regla:prensa-persona-v2+prensa-corroboracion-v2
    creado_por     TEXT NOT NULL DEFAULT 'regla:prensa-persona-v2',  -- regla:<nombre>-vN o asistente:claude
    creado_en      TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%SZ', 'now')),
    PRIMARY KEY (ente_id, pieza_id)
);
CREATE INDEX idx_prensa_persona_fecha   ON prensa_persona (ente_id, fecha DESC);
CREATE INDEX idx_prensa_persona_pieza   ON prensa_persona (pieza_id);
CREATE INDEX idx_prensa_persona_estado  ON prensa_persona (corroboracion, ente_id);
