# inst/sql/

Migraciones del esquema de la base (SQLite, portable a PostgreSQL). `db_migrar()` aplica, en orden y cada una en su transacción, los archivos `NNN_*.sql` que no constan en la tabla `esquema_version`.

- **Una migración aplicada no se edita:** un cambio de esquema es siempre un archivo nuevo con el siguiente número libre.
- **Huecos en la numeración:** los números **019, 033 y 062** se retiraron y no se reutilizan. No se renumera, para no romper bases ya migradas.
- Convenciones: comentarios en líneas propias que empiezan por `--`; cada sentencia acaba en `;` al final de línea.
- La prueba `tests/testthat/test-migraciones.R` aplica todas las migraciones sobre una base vacía en memoria.
