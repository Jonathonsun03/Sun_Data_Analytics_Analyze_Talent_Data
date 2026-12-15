# Talent Dashboard Render Wrapper

This folder contains a Linux wrapper for rendering the Quarto creator analytics
dashboard for one talent at a time.

Dashboard template:

- `r_scripts/notebooks/dashboards/talent_dashboard/index.qmd`

The wrapper produces a static HTML dashboard. The interactive Shiny dashboard
is a separate entrypoint:

- `r_scripts/notebooks/dashboards/talent_dashboard/dashboard.qmd`

The read-only title-classification operations dashboard is:

- `r_scripts/notebooks/dashboards/data_admin/classification_dashboard/dashboard.qmd`

The read-only raw talent data administration dashboard is:

- `r_scripts/notebooks/dashboards/data_admin/raw_data_dashboard/dashboard.qmd`

The permission-scoped chatter community dashboard is:

- `r_scripts/notebooks/dashboards/community_dashboard/dashboard.qmd`

## Container Environment Setup

In a restricted container, disable renv's optional system-library sandbox while
retaining its project-local package library, then restore the checked-in R
environment from the repository root:

```bash
export RENV_CONFIG_SANDBOX_ENABLED=FALSE
Rscript --vanilla setup_R_env.R
```

The dashboard runtime is R/Quarto-only and does not require Python. If the
repository's Python notebooks or pipeline tools are also needed, create their
separate environment with the tracked requirements file:

```bash
python3 -m venv .venv
.venv/bin/python -m pip install --upgrade pip
.venv/bin/python -m pip install -r py_scripts/requirements.txt
```

## Run the Interactive Dashboard Continuously

From the repository root, bind the Shiny dashboard to all container interfaces:

```bash
quarto serve r_scripts/notebooks/dashboards/talent_dashboard/dashboard.qmd \
  --host 0.0.0.0 \
  --port 3838
```

Use that command as the container's foreground command and publish container
port `3838`. Configure the container runtime's restart policy separately if the
process should restart after a failure or host reboot.

Run the classification operations dashboard on a separate internal port:

```bash
quarto serve \
  r_scripts/notebooks/dashboards/data_admin/classification_dashboard/dashboard.qmd \
  --host 0.0.0.0 \
  --port 3839
```

Place this administrative endpoint behind an authenticated reverse proxy.

Run the chatter community dashboard on another internal port:

```bash
quarto serve \
  r_scripts/notebooks/dashboards/community_dashboard/dashboard.qmd \
  --host 0.0.0.0 \
  --port 3841
```

Place it behind the same Cloudflare permissions proxy as the creator dashboard;
do not expose port `3841` directly.

Run the raw talent data explorer on another internal port:

```bash
quarto serve \
  r_scripts/notebooks/dashboards/data_admin/raw_data_dashboard/dashboard.qmd \
  --host 0.0.0.0 \
  --port 3840
```

## Basic Usage

Render the dashboard for one talent from the datalake:

```bash
bin/linux/render_dashboards/run_talent_dashboard.sh --talent "Avaritia Hawthorne"
```

Render a specific publish-date window:

```bash
bin/linux/render_dashboards/run_talent_dashboard.sh \
  --talent "Avaritia Hawthorne" \
  --start-date 2026-01-01 \
  --end-date 2026-06-30
```

Limit the dashboard to selected content types:

```bash
bin/linux/render_dashboards/run_talent_dashboard.sh \
  --talent "Avaritia Hawthorne" \
  --content-types live,video
```

Use staging data instead of the datalake:

```bash
bin/linux/render_dashboards/run_talent_dashboard.sh \
  --talent "Avaritia Hawthorne" \
  --data-source staging
```

## Options

- `--talent NAME`: talent folder/name/query passed to the dashboard params.
- `--data-source datalake|staging`: source root resolver used by the dashboard.
- `--data-root PATH`: explicit data root override.
- `--start-date YYYY-MM-DD`: optional publish-date start window.
- `--end-date YYYY-MM-DD`: optional publish-date end window.
- `--content-types LIST`: comma-separated list, usually `live,video,short`.
- `--reference-day DAY`: reference weekday for weekday comparison logic.
- `--output-dir PATH`: explicit directory override for rendered HTML.
- `--output FILE`: output HTML filename.
- `--dry-run`: print the command and temporary params file path without rendering.

## Output

By default, the wrapper resolves the selected talent folder and writes under
that talent's report directory:

```text
<talent_data_root>/<resolved_talent_folder>/reports/dashboard_overall/
```

For example, `--talent "Leia Memoria"` resolves to:

```text
/mnt/datalake/DataLake/Sun_Data_Analytics/Talent_data/Leia Memoria【Variance Project】/reports/dashboard_overall/
```

The default filename is:

```text
creator_analytics_dashboard_<talent_slug>.html
```

Use `--output-dir` when you need to render to a local review directory instead
of the talent delivery folder.

## PostgreSQL cutover on the creator host

The production creator service runs in CT 105 under jonathon. Follow the
[analytics socket setup](../analytics/README.md#postgresql-dashboard-clients)
on CT 104 first. The deployment patch must include the five client QMD
entrypoints, shared data loaders, connection and query helpers and
`r_scripts/tests/check_postgres_dashboard.R`. Verify the patch against the
serving checkout before installation. Preserve any host-specific edits.

Run the reviewed `activate_creator_postgres.sh` as root on CT 105 with
`SDA_DASHBOARD_PG_SOCKET` set to the shared private directory. Pass a client
patch path and its independently verified SHA-256. For a staged copy of
the installer verify its checksum in a private root-owned location first.
The installer checks the service identity, checkout, socket and port.
Set `SDA_DRIVER_SHA256` to the verified digest of the adjacent
`driver.tar.gz` (DBI and RPostgres for Debian 13 x86_64, R 4.5.0).
The installer extracts both as jonathon into a separate service library,
installs libpq5 if absent and saves the previous rendered HTML before restart.
An existing service library can also be used without a bundle. It tests the reader, applies
the patch as jonathon and runs the read checks before restarting the creator
service. Other services keep their existing settings. If the service fails
its local HTTP check, the installer attempts to revert that patch and the
new drop-in. Verify the authorized dashboard in a browser separately.

To revert a successful switch, rename only the creator service's
`90-postgresql.conf` drop-in to a non-conf suffix, reload systemd, and
restart `sun-data-talent-dashboard.service`. DuckDB must remain available
for rollback. Remove the shared socket only after all consumers have reverted.
