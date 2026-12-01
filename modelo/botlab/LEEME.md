# SOCIAL-LAB · lo que anota el usuario

Solo hay que escribir lo mínimo; lo demás lo completa el proceso o el asistente.

- **`interes.txt`**: perfiles en los que ves algo raro, uno por línea (`@usuario` para X, o un enlace de X o de YouTube; `yt @canal` para YouTube), con el motivo detrás si quieres. La lista «Anotados» de la web copia ya en este formato. El proceso diario (`botlab_interes()`) recopila más de cada uno, una sola vez:
  - **X:** 100 publicaciones (unos 0,50 USD); como mucho 2 perfiles al día y 8 USD al mes;
  - **YouTube:** se vuelve a consultar el perfil (la API no da los comentarios de una persona).
- **`canales.txt`**: canales o personas polarizadores, uno por línea, sin más datos. El asistente los identifica y los pasa a `panel_dirigido.csv`.
- **`panel_dirigido.csv`**: lo mantiene el asistente; es la lista que usa el proceso. Está elegida a mano, no por muestra: sus vídeos van marcados como «panel dirigido» y se analizan aparte.

La marca «de interés» no se publica: significa «recopilar más», no «sospechoso».

- **`retiradas.csv`** (2026-11-15; desde el 2026-11-21 vive en la carpeta privada `$REALIDAD_PRIVADO/botlab/`, fuera del repositorio, con cabecera de ejemplo en `privado.ejemplo/botlab/`): cuentas que se retiran a petición de su titular. Columnas: `red` (`youtube`/`x`), `cuenta_id` (id de la cuenta en su red; en X vale también el @usuario), `fecha`, `motivo_publico` (texto breve que puede publicarse, sin datos personales). Lo que figure aquí lo omite `botlab_exportar_perfiles()` por completo (ficha, índice, listas de «responde a», «le responden» y «coincide con») y `procesos/30_analizar/botlab_menciones.py` (mensajes y cuentas que citan), y `x_exportar_perfiles()`. En la base no se borra nada. El enlace «¿Es tu cuenta? Pide su retirada» de cada ficha abre un correo con el asunto «Retirada BOT-LAB: <red> <id>».
- **Datos de contacto en el perfil** (mismo día): descripción, nombre, usuario y lugar de cada perfil pasan por `datos_personales.csv` con `.bl_dp_reglas_perfil()` (como las reglas de los mensajes, pero sin la excepción de correos genéricos `info@`/`contacto@`, que en un perfil son contacto de un canal o negocio). La marca es la misma, «[dato personal retirado]».

- **`cuentas_publicas.csv`** (2026-11-15, decisión del usuario): cuentas que salen **con su nombre** en la web aunque no lo dedujera ya otra regla (columnas `red`, `cuenta` = id o usuario, `motivo`). Las excepciones que no deben figurar en el repositorio van en `cuentas_publicas_local.csv` (mismas columnas, excluido de git). Las demás cuentas con nombre salen de reglas: canal vigilado por el proyecto (tabla `canal`), cuenta de un ente con ficha en Wikidata y canal que publica los vídeos recogidos. Cualquier otra cuenta (particulares) sale con un **seudónimo** estable («Perfil-…»); lo calcula `procesos/40_publicar/botlab_seudonimos.py` con una sal que vive fuera del repositorio (`~/.config/realidad/botlab_sal`).
- **`exclusion_perfiles.csv`** (2026-11-15): reglas (`id`, `categoria`, `campo` = `descripcion` y/o `texto`, `patron` = regex sin distinguir mayúsculas, `nota`) que dejan a un perfil **fuera de la web**: menores que se declaran tales y categorías especiales del art. 9 RGPD declaradas por la propia persona. Se guardan en la base. Medida de precisión y recall en `notas/plan_botlab.md`.
