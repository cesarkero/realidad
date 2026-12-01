# realidad 0.1.0 (01-12-2026)

Primera versión pública del código, dos días después de las elecciones generales del 29-N.

- Paquete R `realidad`: conectores (Congreso, Senado, BOE, medios, Wikidata local, series oficiales), análisis y exportadores de la web.
- Esquema SQLite con migraciones numeradas en `inst/sql/`.
- Reglas públicas y editables en `modelo/`, con su procedencia en `modelo/PROCEDENCIA.md`.
- Web estática con Quarto (`web/`): AHORA, DICEN, HACEN, OPINAN, METAPOLÍTICA y SOCIAL-LAB.
- Scripts de Python para transcripción local, OCR, extracto de Wikidata y análisis de SOCIAL-LAB, con sus dependencias en `py/requirements-*.txt`.
- Pruebas mínimas (`tests/testthat/`): migraciones sobre una base vacía, lectura de las reglas de `modelo/` y criterio de tolerancia del contraste de cifras.
- Avisos: `LICENSE` (EUPL-1.2), `LICENSE-datos.md` (CC BY 4.0), `docs/TERCEROS.md`, `.github/SECURITY.md` y `.github/CONTRIBUTING.md`.
