-- =============================================================================
-- 078_resolucion_contexto.sql — asistente:claude, 2026-12-06 (usuario:
-- «adelante», mejora 1: herencia de contexto).
-- Dos columnas en afirmacion_resolucion para saber de dónde sale el ámbito y
-- el periodo de una cifra cuando la frase no los dice:
--   propia   lo dice la frase
--   vecina   lo dice una frase cercana del mismo hablante (±2)
--   pieza    lo dice el título del programa o el lugar del acto
--   emision  el periodo se toma de la fecha de emisión
-- NULL = no se ha podido heredar. Sirve para que el veredicto pueda decir
-- «según el contexto, habla de Melilla» y para medir cuánto aporta cada
-- origen. Ninguna fila de `afirmacion` cambia. Deshacer: ALTER TABLE DROP
-- COLUMN (SQLite >= 3.35).
-- =============================================================================
ALTER TABLE afirmacion_resolucion ADD COLUMN ambito_origen TEXT;
ALTER TABLE afirmacion_resolucion ADD COLUMN periodo_origen TEXT;
