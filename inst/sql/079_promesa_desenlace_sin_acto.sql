-- =============================================================================
-- 079_promesa_desenlace_sin_acto.sql — asistente:claude, 2026-12-12 (usuario:
-- «sí, aplica las etiquetas y publícalas»).
-- Añade el desenlace 'sin_acto' («medible, sin acto hallado»): promesa de
-- partido de Gobierno, legislatura cerrada, que el clasificador local
-- (regla:promesa-medible-v1) da por medible pero sin acto encontrado. Es
-- neutro: no cuenta como incumplida. SQLite no cambia un CHECK en sitio: se
-- reconstruye la tabla con las mismas columnas y filas.
-- Deshacer: reconstruir igual sin 'sin_acto' (antes, pasar esas filas a
-- 'no_medible'); copia de la tabla en
-- procesos/90_mantener/_copias/2026-12-12_etiquetas/promesa_desenlace.tsv
-- =============================================================================
CREATE TABLE promesa_desenlace_n (
    promesa_origen TEXT NOT NULL CHECK (promesa_origen IN ('programa',
        'candidata', 'compromiso')),
    promesa_id TEXT NOT NULL,
    tipo TEXT NOT NULL,
    desenlace TEXT NOT NULL CHECK (desenlace IN ('cumplida', 'incumplida',
        'parcial', 'vencida', 'en_plazo', 'no_medible', 'sin_acto')),
    variante TEXT CHECK (variante IN ('rectifica')),
    motivo TEXT NOT NULL,
    regla TEXT NOT NULL,
    cuenta INTEGER NOT NULL DEFAULT 0,
    cuenta_desenlace INTEGER NOT NULL DEFAULT 0,
    evidencia_id TEXT,
    evidencia_titulo TEXT,
    evidencia_fecha TEXT,
    evidencia_url TEXT,
    version_reglas TEXT NOT NULL,
    creado_por TEXT NOT NULL,
    creado_en TEXT NOT NULL,
    explicacion TEXT,
    PRIMARY KEY (promesa_origen, promesa_id)
);
INSERT INTO promesa_desenlace_n SELECT promesa_origen, promesa_id, tipo,
    desenlace, variante, motivo, regla, cuenta, cuenta_desenlace,
    evidencia_id, evidencia_titulo, evidencia_fecha, evidencia_url,
    version_reglas, creado_por, creado_en, explicacion
    FROM promesa_desenlace;
DROP TABLE promesa_desenlace;
ALTER TABLE promesa_desenlace_n RENAME TO promesa_desenlace;
CREATE INDEX ix_promesa_desenlace ON promesa_desenlace (desenlace,
    cuenta_desenlace);
