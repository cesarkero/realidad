-- =============================================================================
-- 077_contraste_descarte.sql — asistente:claude, 2026-12-05 (usuario: «sí»,
-- decisión 1 de la tanda de mejora del contraste).
-- Por qué un conector deja pendiente una cifra: una fila por afirmación y
-- regla, escrita por `contraste_descarte_escribir()` (R/contraste_guardas.R).
-- Sustituye al recuento mudo de «sin regla» de cada conector, que no decía
-- cuál de las comprobaciones había cortado.
--   motivo  nombre de la guarda que descartó la frase («más de un
--           porcentaje», «sin verbo de hecho»…). Lo fija cada conector.
-- Ninguna fila de `afirmacion` cambia. Deshacer: DROP TABLE.
-- =============================================================================
CREATE TABLE contraste_descarte (
    afirmacion_id TEXT NOT NULL REFERENCES afirmacion(id),
    regla TEXT NOT NULL,
    motivo TEXT NOT NULL,
    creado_en TEXT NOT NULL,
    PRIMARY KEY (afirmacion_id, regla)
);
CREATE INDEX idx_descarte_regla ON contraste_descarte(regla, motivo);
