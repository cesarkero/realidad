-- 045: promesas de los programas electorales (frases con compromiso, por las reglas de modelo/promesas/)
CREATE TABLE IF NOT EXISTS programa_promesa (
    id              TEXT PRIMARY KEY,
    programa_id     TEXT NOT NULL REFERENCES programa_electoral(id),
    pagina          INTEGER,
    medida          TEXT,
    frase           TEXT NOT NULL,
    regla           TEXT NOT NULL,
    objeto_tipo     TEXT,
    objeto_texto    TEXT,
    plazo           TEXT,
    plazo_literal   TEXT,
    estado          TEXT NOT NULL DEFAULT 'pendiente',
    motivo          TEXT,
    evidencia_url   TEXT,
    version_reglas  TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    UNIQUE (programa_id, frase)
);
