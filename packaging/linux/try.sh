#!/bin/sh
# Installs the package in the given directory, tries it, and removes it again.
# For containers that are thrown away: it installs a virtual display too.
set -eux
if command -v apt-get; then
  export DEBIAN_FRONTEND=noninteractive
  apt-get update -q
  apt-get install -y -q --no-install-recommends "./$(ls "$1"/*.deb)"
  extra="apt-get install -y -q --no-install-recommends xvfb dbus adwaita-icon-theme fonts-dejavu-core"
  remove="apt-get remove -y powerdeck"
elif command -v dnf; then
  dnf install -y "./$(ls "$1"/*.rpm)"
  extra="dnf install -y xorg-x11-server-Xvfb dbus-daemon adwaita-icon-theme dejavu-sans-fonts"
  remove="dnf remove -y powerdeck"
else
  zypper -n install --allow-unsigned-rpm "./$(ls "$1"/*.rpm)"
  extra="zypper -n install xorg-x11-server-Xvfb dbus-1-daemon adwaita-icon-theme dejavu-fonts"
  remove="zypper -n remove powerdeck"
fi

# Before anything else is installed, so that what it depends on is complete.
if ldd /usr/bin/powerdeck /usr/bin/powerdeck-ui | grep 'not found'; then exit 1; fi
rule=/usr/lib/udev/rules.d/70-powerdeck.rules
test "$(cat packaging/70-powerdeck.rules)" = "$(cat "$rule")"
grep -x 'ExecStart=/usr/bin/powerdeck-ui --background' /usr/lib/systemd/user/powerdeck.service
powerdeck pages --settings test/fixtures/settings-v2.json
powerdeck inspect test/fixtures/moving.webp

$extra
export DISPLAY=:9 GDK_BACKEND=x11 GSK_RENDERER=cairo HOME=/tmp/home
mkdir -p "$HOME"
Xvfb :9 -screen 0 1280x800x24 >/dev/null 2>&1 &
display=$!
sleep 3
status=0
dbus-run-session -- timeout 10 powerdeck-ui || status=$?
kill "$display"
test "$status" = 124   # it was still open when its time was up

$remove
test ! -e "$rule"
test ! -e /usr/bin/powerdeck
