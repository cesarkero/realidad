# INVENTE: Inventario de Entes del Sector Público Local

Fuente: Ministerio de Hacienda, Secretaría General de Financiación Autonómica y
Local, «Listado Inventario» de
`https://serviciostelematicosext.hacienda.gob.es/sgcief/InventarioBDGEL/`
(apartado Utilidades, acceso anónimo). Una sola petición GET con el
User-Agent del proyecto (el host no tiene robots.txt, 404; condiciones de
reutilización del Ministerio: comercial y no comercial, citando la fuente).
- `ListadoInventario_20261126.html`: 15.864 filas (entidad local y dependiente
  con CIF, tipo, clasificación y participación mayoritaria), generado el
  26-11-2026; sha256 en `ListadoInventario_20261126.sha256`.
- Se lee con `procesos/10_recoger/invente_leer.R` →
  `data/borme/invente_dependientes.csv` (solo entes dependientes).
- Uso: comprobar que una sociedad del BORME es del sector público local
  (`publica_fuente = "INVENTE"`, regla:borme-cruce-v6). Si se vuelve a bajar,
  una petición por mes como máximo.
