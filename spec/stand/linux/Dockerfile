FROM debian:bookworm-slim AS desktop

RUN apt-get update && apt-get install -y --no-install-recommends \
    at-spi2-core chromium dbus dbus-x11 fonts-dejavu-core fonts-noto-color-emoji \
    gedit ghc gir1.2-atspi-2.0 libatspi2.0-dev libglib2.0-bin libglib2.0-dev libx11-dev openbox python3-gi x11-utils \
    x11-xkb-utils x11-xserver-utils xauth xvfb \
    && rm -rf /var/lib/apt/lists/*

ENV LANG=C.UTF-8 GDK_BACKEND=x11
WORKDIR /work

RUN <<'EOF_SCRIPT'
cat >/usr/local/bin/blindly4-atspi-observer <<'EOF_OBSERVER'
#!/usr/bin/python3
import gi

gi.require_version("Atspi", "2.0")
from gi.repository import Atspi, Gio

Atspi.init()
listener = Atspi.EventListener.new(lambda *_: None)
if not listener.register("object:state-changed:focused"):
    raise SystemExit("Could not register the AT-SPI observer")

session = Gio.bus_get_sync(Gio.BusType.SESSION, None)
Gio.bus_own_name_on_connection(session, "org.blindly4.Stand.Atspi", Gio.BusNameOwnerFlags.NONE, None, None)
Atspi.event_main()
EOF_OBSERVER
chmod 755 /usr/local/bin/blindly4-atspi-observer

cat >/usr/share/dbus-1/services/org.blindly4.Stand.Atspi.service <<'EOF_SERVICE'
[D-BUS Service]
Name=org.blindly4.Stand.Atspi
Exec=/usr/local/bin/blindly4-atspi-observer
EOF_SERVICE

cat >/etc/chromium.d/blindly4-live <<'EOF_CHROMIUM'
if [ "${BLINDLY4_LIVE:-0}" = 1 ]; then
    CHROMIUM_FLAGS="$CHROMIUM_FLAGS --test-type --disable-features=WebUIOmniboxPopup,WebUIOmniboxFullPopup,WebUIOmniboxAimPopup"
fi
EOF_CHROMIUM
EOF_SCRIPT

FROM desktop AS live

RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates elan procps zstd \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /work/spec
COPY spec/lean-toolchain ./
RUN elan toolchain install "$(cat lean-toolchain)"
COPY spec/lakefile.lean spec/Main.lean ./
COPY spec/Tests/ ./Tests/
COPY spec/stand/ ./stand/
RUN lake build

RUN <<'EOF_SCRIPT'
cat >/usr/local/bin/run-live-stand <<'EOF_RUN'
#!/bin/sh
set -eu
ready_dir=$(mktemp -d)
mkfifo "$ready_dir/openbox"
openbox --startup "sh -c 'echo ready > \"$ready_dir/openbox\"'" >/tmp/openbox.log 2>&1 &
read -r ready < "$ready_dir/openbox"
rm -r "$ready_dir"
dbus-send --session --print-reply --dest=org.a11y.Bus /org/a11y/bus \
    org.freedesktop.DBus.Properties.Set string:org.a11y.Status string:IsEnabled variant:boolean:true >/dev/null
gdbus call --session --dest org.blindly4.Stand.Atspi --object-path /org/blindly4/Stand/Atspi \
    --method org.freedesktop.DBus.Peer.Ping --timeout 2 >/dev/null
setxkbmap us
export BLINDLY4_LIVE=1
export BLINDLY4_STAND_HOST=${BLINDLY4_STAND_HOST:-127.0.0.1}
export BLINDLY4_STAND_PORT=${BLINDLY4_STAND_PORT:-43181}
export BLINDLY4_WITNESS_PORT=${BLINDLY4_WITNESS_PORT:-43182}
exec "$@"
EOF_RUN
chmod +x /usr/local/bin/run-live-stand
EOF_SCRIPT

ENTRYPOINT ["timeout", "--kill-after=10s", "10m", "xvfb-run", "-a", "-s", "-screen 0 1440x900x24", "dbus-run-session", "--", "/usr/local/bin/run-live-stand"]
CMD [".lake/build/bin/acceptance"]
