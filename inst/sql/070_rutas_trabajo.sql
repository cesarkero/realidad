-- 070 · Las carpetas de trabajo salen de fuentes/ a data/ (2026-11-24, usuario: «dejar el repositorio limpio y funcional»).
-- Solo dos filas de `fuente` apuntaban a una de ellas: PDF del BOE de listas traídos del mini PC, que son fuente primaria
-- y pasan a fuentes/VINCULOS/BOE/pdf/, junto a los demás BOE de listas.
UPDATE fuente SET ruta_archivo = replace(ruta_archivo, 'fuentes/MINIPC/boe_listas/', 'fuentes/VINCULOS/BOE/pdf/')
 WHERE ruta_archivo LIKE '%fuentes/MINIPC/boe_listas/%';
