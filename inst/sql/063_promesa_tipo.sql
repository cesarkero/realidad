-- Propuesta 063 (2026-11-14, subagente verdad; asistente:claude): tipo de promesa y su medida.
-- Guarda lo que calcula R/promesas_tipo.R (regla:promesa-tipo-v1) para programas y promesas dichas.
-- Hoy sale en data/promesas/tipos/promesa_tipo.csv (18.250 filas). Sin verificar.
CREATE TABLE IF NOT EXISTS promesa_tipo (
    promesa_origen    TEXT NOT NULL CHECK (promesa_origen IN ('programa', 'candidata')),
    promesa_id        TEXT NOT NULL,                 -- programa_promesa.id o promesa_candidata.id
    tipo              TEXT NOT NULL CHECK (tipo IN ('negativa','presupuestaria','cuantitativa','normativa','institucional','no_medible')),
    regla             TEXT,                          -- id de la regla de modelo/promesas/tipos.csv que decide
    confianza         TEXT CHECK (confianza IN ('alta','media')),
    meta              TEXT,                          -- cifra con unidad si es cuantitativa o presupuestaria
    indicador         TEXT,                          -- modelo/promesas/indicadores_meta.csv
    modo              TEXT,                          -- serie | norma_boe | norma_boe+serie
    serie             TEXT,                          -- serie(s) oficial(es) de modelo/fuentes/series.csv
    conector          TEXT CHECK (conector IN ('si','parcial','falta')),
    motivo_no_medible TEXT,
    cuenta            INTEGER NOT NULL DEFAULT 0,    -- 1 si el tipo supera el umbral (precisión >= 0,80, n >= 15) en modelo/promesas/tipos_techo.csv
    version_reglas    TEXT NOT NULL,                 -- promesa-tipo-v1
    creado_por        TEXT NOT NULL,                 -- regla:promesa-tipo-v1
    creado_en         TEXT NOT NULL,
    PRIMARY KEY (promesa_origen, promesa_id)
);
CREATE INDEX IF NOT EXISTS ix_promesa_tipo_tipo ON promesa_tipo (tipo, cuenta);
-- Deshacer: DROP TABLE promesa_tipo;
