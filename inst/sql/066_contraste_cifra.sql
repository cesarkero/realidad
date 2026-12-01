-- 066 (2026-11-20, principal; usuario: «los datos contrastados se muestran con mucho texto y muy ilegibles; sería bueno presentar algo
-- más gráfico y riguroso para entender mejor esto de las magnitudes»). Contraste de cada cifra en datos estructurados, para que DICEN
-- lo dibuje (dicho frente a oficial, relativos, tendencia) en vez de un párrafo. La nota de texto (afirmacion.nota_contraste) se queda
-- como explicación completa, plegada.
-- Una fila por cifra y medida oficial: una cifra puede compararse con varias medidas (p. ej. recaudación tributaria e ingresos totales).
CREATE TABLE IF NOT EXISTS contraste_cifra (
    id              INTEGER PRIMARY KEY AUTOINCREMENT,
    afirmacion_id   TEXT NOT NULL REFERENCES afirmacion(id),
    orden           INTEGER NOT NULL DEFAULT 1,     -- orden de la cifra dentro de la frase
    cifra_dicha     TEXT NOT NULL,                  -- tal como se dijo: «220.000 millones de euros»
    valor_dicho     REAL,                           -- normalizado a la unidad: 220000
    unidad          TEXT,                           -- «M€», «%», «personas», «viviendas»…
    magnitud        TEXT,                           -- qué se afirma que mide: «aumento de la recaudación»
    periodo_dicho   TEXT,                           -- el periodo que dice o se entiende: «2018→2026»
    serie           TEXT,                           -- clave de modelo/fuentes/series.csv
    medida          TEXT,                           -- nombre legible de la medida oficial: «AEAT, ingresos tributarios netos»
    periodo         TEXT,                           -- periodo comparado: «2018→2025»
    valor_oficial   REAL,                           -- el valor oficial comparable con valor_dicho (misma unidad)
    valor_inicio    REAL,                           -- nivel al inicio y al final del periodo (para dibujar el cambio)
    valor_fin       REAL,
    diferencia_pct  REAL,                           -- (dicho − oficial) / oficial × 100
    constantes_pct  REAL,                           -- variación en euros constantes, si es dinero
    pct_pib_inicio  REAL,                           -- % del PIB al inicio y al final, si procede
    pct_pib_fin     REAL,
    por_habitante   REAL,                           -- valor por habitante (o por persona en necesidad, dicho en «medida»)
    tendencia       TEXT,                           -- JSON [[periodo, valor], …] para la línea de tendencia
    veredicto       TEXT,                           -- coincide · no_coincide · otra_magnitud · sin_dato
    seguridad       TEXT CHECK (seguridad IN ('alta', 'media', 'baja') OR seguridad IS NULL),
    porque          TEXT,                           -- una o dos frases: el porqué del veredicto de esta medida
    documento_id    TEXT,                           -- documento archivado (sha256) del que sale el valor oficial
    autor           TEXT NOT NULL,                  -- regla:<nombre>-vN o asistente:claude
    creado_en       TEXT NOT NULL DEFAULT (datetime('now'))
);
CREATE INDEX IF NOT EXISTS contraste_cifra_afirmacion ON contraste_cifra(afirmacion_id);
-- Deshacer: DROP TABLE contraste_cifra;
