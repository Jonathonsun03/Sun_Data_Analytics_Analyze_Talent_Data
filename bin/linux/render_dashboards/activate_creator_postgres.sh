#!/bin/bash
# CT 105 operator entrypoint. Keep application code and R installs unprivileged.
set -euo pipefail
export LANG=C.UTF-8 LC_ALL=C.UTF-8 TZ=UTC
unit=sun-data-talent-dashboard.service
repo=/srv/projects/Sun_Data_Analytics_Analyze_Talent_Data
socket=${SDA_DASHBOARD_PG_SOCKET:?Set SDA_DASHBOARD_PG_SOCKET}
driver=/home/jonathon/.local/share/sda-dashboard/driver-4.5
patch=${1:?Provide the reviewed client patch}
digest=${2:?Provide the expected SHA-256}
[[ "$(hostname -s)" == shiny-dashboard && $EUID == 0 ]]
[[ "$socket" =~ ^/[a-zA-Z0-9_./-]+$ && "$digest" =~ ^[a-f0-9]{64}$ ]]
[[ "$(systemctl show "$unit" -p User --value)" == jonathon ]]
[[ "$(systemctl show "$unit" -p WorkingDirectory --value)" == "$repo" ]]
[[ "$(stat -c %U:%a "$socket/.s.PGSQL.5432")" == jonathon:600 ]]
systemctl is-active --quiet "$unit"
drop="/etc/systemd/system/$unit.d/90-postgresql.conf"
[[ ! -e "$drop" && ! -L "$drop" ]]
port=$(systemctl show "$unit" -p ExecStart --value | sed -nE 's/.*--port[= ]+([0-9]+).*/\1/p')
[[ "$port" =~ ^[0-9]+$ ]]
command -v curl >/dev/null
cd "$repo"
app() {
  runuser -u jonathon -- env HOME=/home/jonathon LC_ALL=C.UTF-8 TZ=UTC \
    SDA_DASHBOARD_R_LIBRARY="$driver" SDA_DASHBOARD_BACKEND=postgres SDA_CREATOR_SNAPSHOTS=postgres \
    SDA_DASHBOARD_PG_SOCKET="$socket" SDA_DASHBOARD_SOCKET_OWNER=jonathon "$@"
}
echo "Checking release against the Shiny checkout"
app bash -euc '
  [[ $(sha256sum "$1" | cut -d" " -f1) == "$2" ]]
  git apply --check "$1"
' bash "$patch" "$digest"
if [[ -n ${SDA_DRIVER_SHA256:-} ]]; then
  bundle="$(dirname "$patch")/driver.tar.gz"
  [[ "$SDA_DRIVER_SHA256" =~ ^[a-f0-9]{64}$ ]]
  [[ "$(sha256sum "$bundle" | cut -d" " -f1)" == "$SDA_DRIVER_SHA256" ]]
  app Rscript --vanilla -e 'stopifnot(getRversion() == "4.5.0", R.version$platform == "x86_64-pc-linux-gnu")'
  if ! /sbin/ldconfig -p | grep -F 'libpq.so.5 ' >/dev/null; then
    apt-get install -y --no-install-recommends libpq5
  fi
  app mkdir -p "$driver"
  app tar --no-same-owner -xzf "$bundle" -C "$driver"
else
  [[ -d "$driver" ]] || { echo "Provide the checked driver bundle or install the driver first."; exit 1; }
fi
app Rscript - <<'RS'
.libPaths(c(Sys.getenv("SDA_DASHBOARD_R_LIBRARY"), .libPaths()))
stopifnot(requireNamespace("RPostgres", quietly = TRUE))
con <- DBI::dbConnect(RPostgres::Postgres(), host = Sys.getenv("SDA_DASHBOARD_PG_SOCKET"),
                      requirepeer = "jonathon", user = "sda_reader", port = 5432L,
                      dbname = "talent_lakehouse", connect_timeout = "5",
                      options = "-c default_transaction_read_only=on")
stopifnot(DBI::dbGetQuery(con, "SELECT EXISTS (SELECT FROM classification.title_classification_results) AS ok")$ok)
DBI::dbDisconnect(con)
RS
html=r_scripts/notebooks/dashboards/talent_dashboard/dashboard.html
if [[ -f "$html" ]]; then
  saved=$(app mktemp /home/jonathon/.local/share/sda-dashboard/dashboard.html.XXXXXXXX)
  app cp -- "$html" "$saved"
  echo "Previous rendered HTML saved at $saved"
fi
app bash -euc '
  [[ $(sha256sum "$1" | cut -d" " -f1) == "$2" ]]
  git apply "$1"
' bash "$patch" "$digest"
rollback() {
  local status=$?
  trap - EXIT
  if ((status != 0)); then
    echo "Reverting the creator service switch" >&2
    if [[ -f "$drop" ]]; then mv "$drop" "$drop.disabled-$(date +%s)"; fi
    if [[ $(sha256sum "$patch" | cut -d" " -f1) == "$digest" ]]; then
      app git apply --reverse "$patch" || echo "Review checkout changes before retrying." >&2
    fi
    systemctl daemon-reload
    systemctl restart "$unit"
  fi
  exit "$status"
}
trap rollback EXIT
app Rscript r_scripts/tests/check_postgres_dashboard.R
install -d -m 0755 "/etc/systemd/system/$unit.d"
( set -C; cat > "$drop" <<EOF
[Service]
Environment=SDA_DASHBOARD_R_LIBRARY=$driver
Environment=SDA_DASHBOARD_BACKEND=postgres
Environment=SDA_CREATOR_SNAPSHOTS=postgres
Environment=SDA_DASHBOARD_PG_SOCKET=$socket
Environment=SDA_DASHBOARD_SOCKET_OWNER=jonathon
EOF
)
systemctl daemon-reload
systemctl restart "$unit"
for attempt in {1..45}; do
  if systemctl is-active --quiet "$unit" &&
     curl -fs -o /dev/null --max-time 4 "http://127.0.0.1:$port/"; then
    pid=$(systemctl show "$unit" -p MainPID --value)
    [[ $pid =~ ^[1-9][0-9]*$ ]]
    tr '\0' '\n' < "/proc/$pid/environ" | grep -Fx 'SDA_CREATOR_SNAPSHOTS=postgres' >/dev/null
    echo "Creator service is answering locally on port $port with PostgreSQL selected. Verify an authorized dashboard session."
    exit 0
  fi
  sleep 2
done
echo "Creator dashboard failed its local HTTP check." >&2
exit 1
