#!/usr/bin/env bash
# Install the verified system workers as one change to the existing nightly timer.
set -euo pipefail
umask 077
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
mode=${1:---dry-run}
[[ $# -le 1 && ( $mode == --dry-run || $mode == --activate ) ]] || exit 2
[[ $(id -un) == jonathon && $(hostname -s) == analytics-base-py313 ]]
root=$PWD
repo="$HOME/sun_data_analytics_projects/Sun_Data_Analytics_Talent_Repo"
viewer=/opt/sda-viewer.6fT8rGMy
writer=/opt/sda-writer
units=/etc/systemd/system
night=talent_analytics_nightly
drop="$night.service.d/zz-postgresql.conf"
workers=(sda-{collect,publish}-{catalog,files}.service sda-publish-viewers.service)
source "$writer/paths.env"
mountpoint -q "$TALENT_CONTROL_MOUNT"
processed="$(realpath -e "$TALENT_DATA_ROOT/../Processed")"
[[ $processed == "$TALENT_CONTROL_MOUNT/"* && $processed =~ ^/[A-Za-z0-9_./-]+$ ]]
[[ $(readlink -e "$writer") == /opt/sda-release.QBfFgGVr ]]
[[ $(stat -c '%U:%G:%a' "$viewer") == root:sda_writer:750 ]]
[[ "$(systemctl show "$night.service" -p User --value)" == jonathon ]]
systemctl is-active --quiet "$night.timer"
systemctl is-active --quiet postgresql@17-main.service
for item in "${workers[@]}" "$drop"; do
  if [[ -e "$units/$item" || -L "$units/$item" ]]; then
    echo "Already present: $item. Inspect the installed configuration before retrying." >&2
    exit 1
  fi
done

stage=$(mktemp -d /tmp/sda-activate.XXXXXXXX)
scratch=
paused=false
installed=()
cleanup() {
  local status=$?
  trap - EXIT
  set +e
  if [[ $paused == true ]]; then
    echo "Installation incomplete. Restoring the prior schedule." >&2
    if (( ${#installed[@]} )); then
      sudo -n rm -- "${installed[@]}" && sudo -n systemctl daemon-reload || {
        echo "Inspect systemd configuration before restarting the timer." >&2
        exit 1
      }
    fi
    sudo -n systemctl start "$night.timer" || echo "Check nightly timer manually." >&2
  fi
  if [[ -n $scratch ]]; then rmdir -- "$scratch"; fi
  rm -rf -- "$stage"
  exit "$status"
}
trap cleanup EXIT
cp -r "$units/$night.service" "$units/$night.service.d" "$stage/"
cp "$repo"/bin/linux/setup/sda-{collect,publish}-{catalog,files}.service "$stage/"
cp "config/systemd/$drop.in" "$stage/$drop"
render() {
  sed -e "s|@RELEASE@|$viewer|g" -e "s|@SCRATCH@|$1|g" \
    config/systemd/sda-publish-viewers.service.in > "$stage/sda-publish-viewers.service"
  SYSTEMD_UNIT_PATH="$stage:" systemd-analyze verify "$stage"/*.service
}
render "$processed/viewer-production"
echo "Checking protected ingestion commands and the two database readers."
(
  cd "$writer"
  export PYTHONPATH="$writer:$writer/packages" TALENT_LIFECYCLE_LIB_ROOT="$writer"
  /usr/bin/python3 -P -S -B -m py_scripts.run.datalake.transfer_identities --help | grep -F -- --apply-catalog-input
  /usr/bin/python3 -P -S -B -m py_scripts.run.datalake.sync_lakehouse --help | grep -F -- --postgres-apply
)
bash "$repo/bin/linux/datalake/sync_lakehouse.sh" --refresh-duckdb --dry-run
if [[ $mode == --dry-run ]]; then
  echo "Preflight passed. No installed units changed."
  exit 0
fi

sudo -v
sudo -n -u sda_writer test -r "$viewer/r_scripts/run/publish_viewer_activity.R"
sudo -n -u sda_writer test -r "$TALENT_DATA_ROOT/Data_lakehouse/talent_lakehouse.duckdb"
sudo -n -u sda_writer test -r "$TALENT_CONTROL_ROOT"
for file in r_scripts/run/publish_viewer_activity.R config/dashboard/company_talents.csv \
    r_scripts/lib/duckdb/viewer_activity_{output,postgres,publish,schema}.R; do
  sudo -n cmp "$root/$file" "$viewer/$file"
done
scratch=$(mktemp -d "$processed/viewer-production.XXXXXXXX")
setfacl -m u:sda_writer:rwx "$scratch"
sudo -n -u sda_writer test -w "$scratch"
render "$scratch"
[[ $(systemctl show "$night.service" -p ActiveState --value) == inactive ]]
[[ ! -e "$TALENT_DATA_ROOT/Logs/collection-active" ]]
sudo -n systemctl stop "$night.timer"
paused=true
[[ $(systemctl show "$night.service" -p ActiveState --value) == inactive ]]
for item in "${workers[@]}" "$drop"; do
  sudo -n install -o root -g root -m 0644 "$stage/$item" "$units/$item"
  installed+=("$units/$item")
done
sudo -n systemctl daemon-reload
for unit in "${workers[@]}" "$night.service"; do
  [[ $(systemctl show "$unit" -p LoadState --value) == loaded ]]
done
commands=$(systemctl show "$night.service" -p ExecStart --value)
[[ $commands == *sda-publish-files.service*sda-publish-viewers.service*--refresh-duckdb* ]]
[[ $commands != *PullAnalytics.sh* && -z $(systemctl show "$night.service" -p ExecStartPost --value) ]]
[[ $(systemctl show "$night.service" -p User --value) == jonathon ]]
sudo -n systemctl start "$night.timer"
paused=false
scratch=
systemctl is-active --quiet "$night.timer"
echo "PostgreSQL nightly chain installed. First publication will run on the existing timer."
systemctl list-timers --all "$night.timer" --no-pager
