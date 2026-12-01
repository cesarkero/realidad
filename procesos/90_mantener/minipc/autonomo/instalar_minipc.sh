#!/usr/bin/env bash
# Instala (o reinstala) las unidades systemd --user de la fase 1 en el mini PC
# y activa los temporizadores. Reversible con --quitar. Requiere linger (ya
# activado: `loginctl enable-linger realidad`), para que corran sin sesión.
set -euo pipefail
raiz="$(cd "$(dirname "$0")/../../../.." && pwd)"
u="$raiz/procesos/90_mantener/minipc/autonomo/systemd"
h="${MINIPC_SSH:-minipc}"
if [ "${1:-}" = "--quitar" ]; then
    ssh "$h" 'systemctl --user disable --now realidad-auto-feeds.timer \
        realidad-auto-pruebas.timer; rm -f ~/.config/systemd/user/realidad-auto-*;
        systemctl --user daemon-reload'
    exit 0
fi
ssh "$h" 'mkdir -p ~/.config/systemd/user ~/autonomo/bandeja'
rsync -a "$u"/ "$h":.config/systemd/user/
ssh "$h" 'systemctl --user daemon-reload &&
    systemctl --user enable --now realidad-auto-feeds.timer \
        realidad-auto-pruebas.timer &&
    systemctl --user list-timers realidad-auto-* --no-pager'
