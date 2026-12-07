#!/usr/bin/env bash
# Usage: lunchtime.sh [minutes]
set -euo pipefail

minutes=${1:-60}

systemctl --user stop lunchtime.timer 2>/dev/null || true
systemd-run --user --quiet --unit=lunchtime --on-active="${minutes}m" --timer-property=AccuracySec=1s \
  notify-send -u critical -a Lunchtime -i appointment-soon \
  -h string:sound-name:alarm-clock-elapsed \
  "Lunch is over" "Back to work!"

echo "Back-to-work alert at $(date -d "+${minutes} min" +%H:%M)"
