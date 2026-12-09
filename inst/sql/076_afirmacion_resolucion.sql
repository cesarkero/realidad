-- =============================================================================
-- 076_afirmacion_resolucion.sql — asistente:claude, 2026-12-05 (usuario: «hay
-- que implementar un sistema de mejora, lo más local posible»).
-- Paso 1 del sistema de contraste: etiquetar por qué una afirmación sigue
-- pendiente, sin tocar su veredicto. Una fila por afirmación resuelta; la
-- escribe `contraste_resolver()` (R/contraste_resolver.R) y la rehace cada
-- vez que cambian las reglas (`regla` lleva la versión).
--   indicador/serie   indicador del catálogo (modelo/afirmaciones/
--                     indicadores.csv) y serie o series candidatas.
--   ambito_tipo       estado | autonomia | provincia | municipio | extranjero
--                     | ue | sin
--   periodo_tipo      anio | trimestre | mes | relativo | sin
--   clase             por qué está pendiente y qué haría falta:
--                     serie_existente  → hay conector; falta emparejar
--                     fuente_nueva     → indicador sin conector (cuál)
--                     falta_contexto   → indicador pero sin periodo o ámbito
--                     sin_indicador    → ninguna serie conocida le pega
-- Ninguna fila de `afirmacion` cambia. Deshacer: DROP TABLE.
-- =============================================================================
CREATE TABLE afirmacion_resolucion (
    afirmacion_id TEXT PRIMARY KEY REFERENCES afirmacion(id),
    indicador TEXT,
    serie TEXT,
    ambito_tipo TEXT,
    ambito TEXT,
    periodo_tipo TEXT,
    periodo TEXT,
    clase TEXT NOT NULL,
    regla TEXT NOT NULL,
    creado_en TEXT NOT NULL
);
CREATE INDEX idx_resolucion_clase ON afirmacion_resolucion(clase, indicador);
