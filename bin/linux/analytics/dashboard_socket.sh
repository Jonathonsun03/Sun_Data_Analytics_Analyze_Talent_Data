#!/bin/bash
# Expose the local reader only to the same mapped UID on the shared ext4 mount.
set -euo pipefail
umask 077
[[ "$(hostname -s)" == analytics-base-py313 && "$(id -un)" == jonathon ]]
source /opt/sda-writer/paths.env
mountpoint -q "$TALENT_CONTROL_MOUNT"
dir=$(realpath -e "$TALENT_DATA_ROOT/../Processed")/pg-client
[[ $dir == "$TALENT_CONTROL_MOUNT/"* && $dir =~ ^/[A-Za-z0-9_./-]+$ ]]
[[ -x /usr/lib/systemd/systemd-socket-proxyd && -S /var/run/postgresql/.s.PGSQL.5432 ]]
[[ "$(loginctl show-user "$USER" --value -p Linger)" == yes ]]
units="$HOME/.config/systemd/user"
name=sda-dashboard-reader
mkdir -p "$units"
if [[ ! -e $dir ]]; then mkdir -m 700 "$dir"; chmod g-s "$dir"; fi
[[ ! -L "$dir" && "$(stat -c %u:%a "$dir")" == "$(id -u):700" ]]
stage=$(mktemp -d)
trap 'rm -f -- "$stage/$name.socket" "$stage/$name.service"; rmdir "$stage"' EXIT
cat > "$stage/$name.socket" <<EOF
[Unit]
Description=Private PostgreSQL dashboard socket
AssertPathIsMountPoint=$TALENT_CONTROL_MOUNT

[Socket]
ListenStream=$dir/.s.PGSQL.5432
SocketMode=0600
RemoveOnStop=yes

[Install]
WantedBy=sockets.target
EOF
cat > "$stage/$name.service" <<'EOF'
[Unit]
Description=Forward dashboard reads as the local peer-mapped reader

[Service]
ExecStart=/usr/lib/systemd/systemd-socket-proxyd /var/run/postgresql/.s.PGSQL.5432
NoNewPrivileges=yes
RestrictAddressFamilies=AF_UNIX
EOF
for ext in service socket; do
  file=$name.$ext
  if [[ -e "$units/$file" ]]; then
    cmp "$stage/$file" "$units/$file"
  else
    install -m 600 "$stage/$file" "$units/$file"
  fi
done
systemctl --user daemon-reload
systemctl --user enable --now "$name.socket"
[[ "$(stat -c %u:%a "$dir/.s.PGSQL.5432")" == "$(id -u):600" ]]
cd "$(dirname "$0")/../../.."
export SDA_DASHBOARD_PG_SOCKET="$dir" SDA_DASHBOARD_SOCKET_OWNER="$USER"
TZ=UTC Rscript --vanilla r_scripts/tests/check_postgres_dashboard.R
