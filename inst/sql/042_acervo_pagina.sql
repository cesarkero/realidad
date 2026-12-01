-- 042: el acervo enlaza a la fuente oficial; la copia propia solo si la oficial ya no está
-- pagina: página oficial del documento (ficha del conjunto, tabla, publicación)
-- disponible: 1/0 en la última comprobación de la descarga oficial; NULL sin comprobar
ALTER TABLE acervo_documento ADD COLUMN pagina TEXT;
ALTER TABLE acervo_documento ADD COLUMN disponible INTEGER;
ALTER TABLE acervo_documento ADD COLUMN comprobado_en TEXT;
