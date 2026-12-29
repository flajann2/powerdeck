#!/bin/sh
# Installs PowerDeck for the current user, and starts it with the session.
# Run it again after an update. To undo: ./install.sh --remove
# With PLUGINS=1 in the environment, it takes plugins.
set -eu
cd "$(dirname "$0")"

bin="$HOME/.local/bin"
share="${XDG_DATA_HOME:-$HOME/.local/share}"
units="${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user"
app=de.atomlogik.PowerDeck

if [ "${1:-}" = --remove ]; then
  systemctl --user disable --now powerdeck.service 2>/dev/null || true
  rm -f "$bin/powerdeck" "$bin/powerdeck-ui" "$units/powerdeck.service" \
    "$share/applications/$app.desktop" "$share/icons/hicolor/scalable/apps/$app.svg"
  systemctl --user daemon-reload
  echo "Removed. Your settings are still in ${XDG_CONFIG_HOME:-$HOME/.config}/powerdeck."
  exit 0
fi

mkdir -p "$bin" "$share/applications" "$share/icons/hicolor/scalable/apps" "$units"
project=
if [ -n "${PLUGINS:-}" ]; then project=--project-file=cabal.plugins.project; fi
# $project is one word or none.
cabal build $project exe:powerdeck exe:powerdeck-ui
for exe in powerdeck powerdeck-ui; do
  # A running program cannot be overwritten, but it can be replaced.
  cp "$(cabal list-bin $project "exe:$exe")" "$bin/.$exe.new"
  mv -f "$bin/.$exe.new" "$bin/$exe"
done
sed "s|^Exec=.*|Exec=$bin/powerdeck-ui|" "packaging/$app.desktop" > "$share/applications/$app.desktop"
cp "packaging/$app.svg" "$share/icons/hicolor/scalable/apps/"
cp packaging/powerdeck.service "$units/"

systemctl --user daemon-reload
systemctl --user enable powerdeck.service
systemctl --user restart powerdeck.service
echo "PowerDeck is running. Click its icon in the status bar, or start it from your launcher, to see the window."
if [ -n "$project" ]; then
  echo "It takes plugins. Use PLUGINS=1 again when you next install, or it will not."
fi
if ! systemctl --user --quiet is-active graphical-session.target; then
  echo
  echo "Your session does not tell systemd when it starts, so PowerDeck will not start by itself at login."
  echo "Have your compositor start it instead. In Hyprland: exec-once = systemctl --user start powerdeck"
fi
