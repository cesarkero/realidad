-- =============================================================================
-- 007_bot_lab.sql  —  La pestaña AVATAR-LAB pasa a llamarse BOT-LAB
--
-- El CHECK de origen_pestana no se puede alterar en SQLite: se rehace la
-- tabla (mismo esquema, nuevo valor permitido) y se traducen las filas.
-- =============================================================================

CREATE TABLE origen_pestana_nueva (
    origen_id  TEXT NOT NULL REFERENCES origen(id),
    pestana    TEXT NOT NULL CHECK (pestana IN ('VERDAD', 'OPINION', 'BOT-LAB')),
    PRIMARY KEY (origen_id, pestana)
);

INSERT INTO origen_pestana_nueva (origen_id, pestana)
SELECT origen_id, CASE WHEN pestana = 'AVATAR-LAB' THEN 'BOT-LAB' ELSE pestana END
FROM origen_pestana;

DROP TABLE origen_pestana;

ALTER TABLE origen_pestana_nueva RENAME TO origen_pestana;
