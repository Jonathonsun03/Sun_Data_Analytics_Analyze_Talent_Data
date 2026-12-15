#!/usr/bin/env bash
# Stage a self-contained R release. Only the protected copy runs as sda_writer.
set -euo pipefail
umask 077
cd "$(dirname "${BASH_SOURCE[0]}")/../../.."
mode=${1:---dry-run}
[[ $# -le 1 && ( $mode == --dry-run || $mode == --install-rollback ) ]] || exit 2
[[ $(hostname -s) == analytics-base-py313 && $(id -un) == jonathon ]]
paths=/opt/sda-writer/paths.env
# Reuse the protected ingestion installation's three path settings.
source "$paths"
mountpoint -q "$TALENT_CONTROL_MOUNT"
[[ $TALENT_DATA_ROOT == "$TALENT_CONTROL_MOUNT/"* && -d $TALENT_CONTROL_ROOT ]]
processed="$(realpath -e "$TALENT_DATA_ROOT/../Processed")"
[[ $processed == "$TALENT_CONTROL_MOUNT/"* ]]
if [[ $mode == --install-rollback ]]; then sudo -v; fi
stage="$(mktemp -d /tmp/sda-viewer.XXXXXXXX)"
trap 'rm -rf -- "$stage"' EXIT
touch "$stage/.here"
rsync -rR config/dashboard/company_talents.csv r_scripts/run/publish_viewer_activity.R \
  r_scripts/lib/utils/{repo_env.R,datalake_root.r} r_scripts/lib/dashboard/data/postgres.R \
  r_scripts/lib/duckdb/{db_connect,viewer_activity_{schema,publish,postgres,output}}.R \
  r_scripts/lib/talent_lifecycle/policy.R "$stage/"
mkdir "$stage/packages"
Rscript --vanilla - <<'RS' > "$stage/libraries"
needed <- c("DBI", "RPostgres", "duckdb", "dplyr", "here", "digest", "readr", "jsonlite")
db <- installed.packages()
packages <- unique(c(needed, unlist(tools::package_dependencies(needed, db, recursive = TRUE))))
for (package in packages) {
  path <- find.package(package)
  if (!startsWith(path, paste0(.Library, "/"))) cat(path, "\n", sep = "")
}
RS
while IFS= read -r package; do
  rsync -r "$package" "$stage/packages/"
done < "$stage/libraries"
rm "$stage/libraries"
(
  cd "$stage"
  export TALENT_REPO_ROOT="$stage" TALENT_DATA_ROOT TALENT_CONTROL_ROOT TALENT_CONTROL_MOUNT
  unset TALENT_DATALAKE_ROOT
  R_LIBS_USER="$stage/packages" R_LIBS_SITE=NULL TALENT_LOAD_REPO_ENV=false \
    Rscript --vanilla - <<'RS'
stopifnot(identical(here::here(), getwd()))
for (pkg in c("RPostgres", "DBI", "duckdb", "dplyr", "digest", "readr", "jsonlite")) {
  stopifnot(requireNamespace(pkg, quietly = TRUE))
}
for (path in list.files("r_scripts", recursive = TRUE, full.names = TRUE)) invisible(parse(path))
source("r_scripts/lib/utils/repo_env.R")
source("r_scripts/lib/utils/datalake_root.r")
source("r_scripts/lib/duckdb/db_connect.R")
load_repo_env(repo_root = here::here())
stopifnot(
  identical(repo_env_repo_root(), getwd()),
  identical(get_datalake_root(), Sys.getenv("TALENT_DATA_ROOT")),
  file.access(talent_lakehouse_db_path(), 4L) == 0L
)
source("r_scripts/lib/duckdb/viewer_activity_publish.R")
invisible(talent_paused_codes())
stopifnot(file.exists("config/dashboard/company_talents.csv"))
message("Protected R package and source checks passed.")
RS
)
if [[ $mode == --dry-run ]]; then
  echo "Dry run only. No installation or database writes."
  exit 0
fi
sudo -n -v
release="$(sudo -n mktemp -d /opt/sda-viewer.XXXXXXXX)"
sudo -n rsync -rpog --chown=root:sda_writer --chmod=D750,F640 "$stage/" "$release/"
sudo -n chgrp sda_writer "$release"
sudo -n chmod 0750 "$release"
echo "Protected release $release"
scratch="$(mktemp -d "$processed/viewer-check.XXXXXXXX")"
trap 'rm -rf -- "$stage"; rmdir -- "$scratch" || echo "Inspect retained workspace $scratch"' EXIT
setfacl -m u:sda_writer:rwx "$scratch"
sudo -n systemd-run --quiet --pipe --wait --collect --unit=sda-viewer-check \
  --uid=sda_writer --gid=sda_writer --working-directory="$release" \
  -p EnvironmentFile="$paths" -E TALENT_REPO_ROOT="$release" \
  -E TALENT_LOAD_REPO_ENV=false -E TZ=UTC \
  -E R_LIBS_USER="$release/packages" -E R_LIBS_SITE=NULL -E HOME=/tmp \
  -E TMPDIR="$scratch" -E SDA_VIEWER_SCRATCH="$scratch" \
  -p NoNewPrivileges=yes -p CapabilityBoundingSet= -p ProtectSystem=strict \
  -p ProtectHome=yes -p PrivateTmp=yes -p RestrictAddressFamilies=AF_UNIX \
  -p ReadWritePaths="$scratch" -p UMask=0077 \
  /usr/bin/Rscript --vanilla r_scripts/run/publish_viewer_activity.R --postgres-rollback
