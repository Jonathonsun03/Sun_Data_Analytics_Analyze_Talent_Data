#!/bin/bash
# CT 104 only. Run as jonathon. No job is started during installation.
set -euo pipefail
cd "$(dirname "$0")/../../.."
[[ $(hostname -s) == analytics-base-py313 && $(id -un) == jonathon && $UID == 1000 ]]
units="$PWD/config/systemd"
user_dir="$HOME/.config/systemd/user"
system_dir=/etc/systemd/system
night=talent_analytics_nightly.service
worker=sun-data-subtitle-backfill.service
timer=sun-data-subtitle-backfill.timer
handoff=sda-subtitle-handoff.service
fallback=sda-subtitle-fallback.service
drop="$night.d/zzzz-subtitles.conf"
[[ $(loginctl show-user "$USER" -p Linger --value) == yes ]]
systemctl is-active --quiet talent_analytics_nightly.timer
[[ $(systemctl show "$night" -p ActiveState --value) =~ ^(inactive|failed)$ ]]
[[ $(systemctl --user show "$worker" -p ActiveState --value) =~ ^(inactive|failed)$ ]]
systemctl show "$night" -p ExecStartPost | grep -Fq sda-publish-dashboard.service
systemd-analyze --user verify "$units/$worker"
SYSTEMD_UNIT_PATH="$units:" systemd-analyze verify "$system_dir/$night" \
  "$units/$handoff" "$units/$fallback" "$system_dir/sda-publish-dashboard.service"
for file in "$handoff" "$fallback" "$drop"; do
  if [[ $file == "$handoff" && -e "$system_dir/$file" ]] && ! cmp -s "$units/$file" "$system_dir/$file"; then
    sed 's/-lt 14/-lt 13/' "$units/$file" | cmp - "$system_dir/$file"
  elif [[ $file == "$drop" && -e "$system_dir/$file" ]] && ! cmp -s "$units/$file" "$system_dir/$file"; then
    sed '/^OnFailure=/d' "$units/$file" | cmp - "$system_dir/$file"
  elif [[ -e "$system_dir/$file" ]]; then
    cmp "$units/$file" "$system_dir/$file"
  fi
done
if ! cmp -s "$units/$worker" "$user_dir/$worker"; then
  # Accept the prior schedule with or without mixed-batch support.
  previous_schedule() {
    sed 's/STOP_AT_2PM_ET/STOP_AT_1PM_ET/' "$units/$worker"
  }
  previous_worker() {
    previous_schedule | sed '/^# A finalized mixed batch/d; /^SuccessExitStatus=10$/d'
  }
  if ! previous_schedule | cmp -s - "$user_dir/$worker" && ! previous_worker | cmp -s - "$user_dir/$worker"; then
    previous_worker | sed 's/STOP_AT_1PM_ET/STOP_AT_NOON_ET/' | cmp - "$user_dir/$worker"
  fi
fi
echo "Verified nightly chain and subtitle units."
if [[ ${1:-} == --check ]]; then exit 0; fi
[[ $# == 0 ]]
sudo -v
cp -n "$user_dir/$worker" "$user_dir/$worker.before-handoff"
sudo install -m 0644 "$units/$handoff" "$system_dir/$handoff"
sudo install -m 0644 "$units/$fallback" "$system_dir/$fallback"
sudo install -m 0644 "$units/$drop" "$system_dir/$drop"
install -m 0644 "$units/$worker" "$user_dir/$worker"
systemctl --user daemon-reload
systemctl --user show "$worker" -p Environment | grep -Fq SUBTITLE_BACKFILL_STOP_AT_2PM_ET=true
sudo systemctl daemon-reload
systemctl show "$night" -p OnSuccess | grep -Fq "$handoff"
systemctl show "$night" -p OnFailure | grep -Fq "$fallback"
systemctl --user disable --now "$timer"
systemctl show "$night" -p OnSuccess -p OnFailure
systemctl --user show "$timer" -p ActiveState -p UnitFileState
echo "Nightly handoff installed. Last admission before 2 PM Eastern. No jobs started."
