#!/bin/sh
# Has udev take in the rule, also for a deck that is already plugged in.
if [ -d /run/udev ] && command -v udevadm >/dev/null; then
  udevadm control --reload-rules || true
  udevadm trigger --action=change --subsystem-match=usb --attr-match=idVendor=0fd9 || true
  udevadm trigger --action=change --subsystem-match=hidraw || true
fi
exit 0
