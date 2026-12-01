-- Propuesta 064 (2026-11-14, subagente verdad; asistente:claude): desenlace unificado de cada promesa.
-- Lo calcula R/promesas_desenlace.R (promesas_desenlace()) y hoy sale en data/promesas/desenlace/desenlace.csv. Sin verificar.
CREATE TABLE IF NOT EXISTS promesa_desenlace (
    promesa_origen   TEXT NOT NULL CHECK (promesa_origen IN ('programa', 'candidata', 'compromiso')),
    promesa_id       TEXT NOT NULL,                 -- programa_promesa.id, promesa_candidata.id o compromiso.id (cmp_…)
    tipo             TEXT NOT NULL,                 -- promesa_tipo.tipo (compromiso: negativa o presupuestaria)
    desenlace        TEXT NOT NULL CHECK (desenlace IN ('cumplida','incumplida','parcial','vencida','en_plazo','no_medible')),
    variante         TEXT CHECK (variante IN ('rectifica')),   -- incumplida porque la propia persona dice lo contrario antes del acto
    motivo           TEXT NOT NULL,
    regla            TEXT NOT NULL,                 -- regla:promesa-institucional-boe-v1, regla:promesa-derogar-v1, regla:compromiso-v1, heredada…
    cuenta           INTEGER NOT NULL DEFAULT 0,    -- el tipo supera el umbral (promesa_tipo.cuenta)
    cuenta_desenlace INTEGER NOT NULL DEFAULT 0,    -- cuenta y desenlace es cumplida, incumplida o parcial: lo que va a la ficha
    evidencia_id     TEXT,                          -- BOE-A-…, aco_… (acervo) o expediente
    evidencia_titulo TEXT,
    evidencia_fecha  TEXT,
    evidencia_url    TEXT,
    version_reglas   TEXT NOT NULL,                 -- promesa-desenlace-v1
    creado_por       TEXT NOT NULL,                 -- regla:promesa-desenlace-v1 (sin verificar)
    creado_en        TEXT NOT NULL,
    PRIMARY KEY (promesa_origen, promesa_id)
);
CREATE INDEX IF NOT EXISTS ix_promesa_desenlace ON promesa_desenlace (desenlace, cuenta_desenlace);
-- Deshacer: DROP TABLE promesa_desenlace;
