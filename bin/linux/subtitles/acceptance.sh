#!/bin/bash
# Installed root-owned on CT100. The worker and all receipt reads run as jonathon.
set -euo pipefail
[[ $(hostname -s) == sda-analytics && $EUID == 0 ]]
gate=/etc/sda-subtitles/acceptance
[[ -f $gate ]] || exit 0
receipt_state() {
  runuser -u jonathon -- /usr/bin/python3 -I - <<'PY'
from pathlib import Path
import json
import re

base = Path.home() / ".local/state/sda-subtitles"
records = list((base / "receipts").glob("*"))
if not records:
    print("waiting")
elif len(records) == 1:
    path = records[0]
    ack = json.loads(path.read_text())
    if not (ack["v"] == 1 and re.fullmatch("[0-9a-f]{32}", path.name)
            and ack["id"] == path.name and re.fullmatch("[0-9a-f]{64}", ack["sha256"])):
        raise ValueError("Invalid subtitle receipt")
    print("committed" if ack["state"] == "committed" else "review")
else:
    raise ValueError("Unexpected additional subtitle receipts")
PY
}
state=$(receipt_state)
if [[ $state == waiting ]]; then
  systemctl start sda-subtitles.service
  state=$(receipt_state)
fi
case "$state" in
  waiting) echo "No receipt yet. Regular timer remains disabled." ;;
  committed)
    systemctl enable --now sda-subtitles.timer
    systemctl is-active --quiet sda-subtitles.timer
    mv -T "$gate" /etc/sda-subtitles/accepted
    systemctl disable --now sda-subtitles-acceptance.timer
    echo "First publication acknowledged. Recurring CT100 subtitle timer active."
    ;;
  *)
    echo "First claim needs operator review. Regular timer remains disabled." >&2
    exit 1
    ;;
esac
