# CP13 reproduction workflow

Python reads the published lakehouse schema in read-only mode using the shared
path resolver. The R qualitative publisher and canonical schema continue to own
the labels and their provenance. The original request archives supply the
input context. Each study verifies that the archived requests used the
published CP13 definition and records the codebook checksum.

| Module | Responsibility |
| --- | --- |
| `source.py` | Read reviewed-status metadata and archived labels from DuckDB. Recover saved input by pipeline run, request ID, and original row ID. |
| `study.py` | Assign whole streams to splits, freeze the human sample, and write study files. |
| `training.py` | Fit the TF-IDF baseline, coordinate model runs, and score archived-label reproduction. |
| `tuned_tfidf.py` | Select context weighting, regularization, and cutoff on validation streams. |
| `modernbert.py` | Fine-tune a local ModernBERT snapshot with PyTorch and Transformers. |
| `small_training_test.py` | Run a bounded CT106 training and validation check, then verify the saved model after reload. |
| `agreement.py` | Choose the cutoff on validation data and compare paired binary decisions. |
| `nlp_remote.py` | Dispatch to CT 106, verify the study, and protect training from cooperating shutdowns. |
| `nlp_startup.py` | Authenticate the Proxmox node, wake it when unreachable, and start CT 106 when stopped. |
| `nlp_artifacts.py` | Resolve the two CT 106 artifact trees and record model and study provenance. |
| `troubleshooting.py` | Check saved models and prediction alignment, rescore validation, and compare cutoffs at a common recall. |
| `troubleshooting_review.py` | Prepare blind review files and reconcile completed labels. |
| `troubleshooting_fit.py` | Compare reviewed labels, nested training-stream subsets, and encoders on the frozen validation rows. |
| `agreement_audit.py` | Sweep saved validation cutoffs for maximum Cohen’s κ and sample disagreements across talents. |
| `example_config.py` | Read the authored TOML for a training contrast set. |
| `targeted_examples.py` | Validate, freeze, and fingerprint a training contrast set. |
| `targeted_fit.py` | Refit the 12-stream control and weighted variant, then compare them at their locked cutoffs. |
| `notebook_runner.py` | Run the maintained CLI from Rounds 2 and 3 and reuse completed experiments by ID. |
| `notebook_review.py` | Join disagreements to frozen text and search, preview, or freeze training contrasts on analytics. |
| `notebook_results.py` | Build shared validation and held-out comparison tables for the notebook. |

The [CP13 validation and error audit](../../notebooks/model_training/cp_13/02_validation_and_error_audit.qmd)
uses the shared `cp13.py` runner's `audit`, `agreement-audit`, `review-audit`,
and `diagnostic-fit` commands. Deploy the updated worker checkout before using
those commands. Diagnostic fits select and report settings on validation.
`agreement-audit --model-run cp13-troubleshooting-001-audit` compares saved
validation probabilities on CT 106. The command returns aggregate metrics
and sample IDs. The notebook reads the matching frozen text on analytics.

The [Round 3 notebook](../../notebooks/model_training/cp_13/03_targeted_training_examples.qmd)
uses `agreement-audit --random-per-group`, `targeted-fit`, and
`targeted-holdout`. The [training example configs](../../notebooks/model_training/cp_13/training_examples/README.md)
list positive and negative item IDs for each named boundary. Round 3 compares
both weighted runs against the same control. A frozen example set lives at
`Processed/model_training/<study>-targeted-examples/<name>/examples.json`.
Analytics validates and writes it. Stage that exact file under the matching
path on the CT 106 study mount. The worker revalidates the study fingerprint,
example IDs, and labels.
The worker records the plan checksum and selected IDs with the weighted
experiment. The control and weighted fit inherit their settings from
`cp13-troubleshooting-001-streams-4` and select their cutoffs on validation.

## Proxmox NLP capability audit

This snapshot records the Proxmox NLP audit from the CP13 setup. Disk space and
software versions are observations from that audit.

| Item | Verified during setup |
| --- | --- |
| Proxmox host and container | `pve-nlp`, CT 106 (`llm-inference-new`) |
| Dedicated model disk | `/dev/sdb1`, ext4, separate from the host system disk |
| Filesystem UUID | `9859cf41-6790-4f81-bf53-2e979c7cfba9` |
| Mount mapping | Host `/mnt/nlp-models/ModelCache` → CT 106 `/mnt/model-cache` |
| Free space | Approximately 721 GiB at audit time |
| CUDA device | GPU 0, NVIDIA GeForce GTX 1080, 8 GiB (`GPU-640d386a-2e10-65fe-08a5-0716f07ac568`) |
| Software | PyTorch `2.13.0+cu126`, Transformers `5.17.0` |
| ModernBERT-base revision | `8949b909ec900327062f0ebf497f51aef5e6f0c8` |
| ModernBERT CUDA check | Forward and backward passes passed with eager attention and `config.reference_compile=False` |

The pinned checkpoint used for CP13 is under
`/mnt/model-cache/nlp-inference/Models/qualitative-codes/base-checkpoints/modernbert-base/8949b909ec900327062f0ebf497f51aef5e6f0c8`.
On December 2, 2026, the CP13 small training test verified training, validation,
saving, and reloading at batch size 1, with about 2.90 GiB peak CUDA memory
allocated during training. The two full CP13 comparisons completed at batch
size 1. Larger batch capacity remains unverified.
[CP13 preflight, small training test, and recorded results](../../notebooks/model_training/cp_13/01_baseline_and_context.qmd#cp13-small-training-test)
[Full CP13 comparison](../../notebooks/model_training/cp_13/01_baseline_and_context.qmd#cp13-context-results)

The CP13 encoder comparison also uses a pinned Microsoft DeBERTa-v3-base
checkpoint in the dedicated cache under
`base-checkpoints/deberta-v3-base/8ccc9b6f36199bec6961081d44eb72fb3f7353f3/`.
On December 3, 2026, its published weight and tokenizer checksums matched.
[Pinned Microsoft checkpoint](https://huggingface.co/microsoft/deberta-v3-base/tree/8ccc9b6f36199bec6961081d44eb72fb3f7353f3)

The first DeBERTa CP13 preflight revealed that the default FP16 load
produced non-finite weights after an AdamW update. The troubleshooting
worker now loads DeBERTa in FP32 and checks the loss during training and
probabilities during scoring, before publishing the experiment.

Reuse these results for the audited configuration. Repeat the relevant capability
test if the GPU, storage mapping, software stack, checkpoint, or training setup
changes in a way that affects what the test established. The launcher still
checks the live execution target, dedicated model storage, and study fingerprint
when it dispatches training. The ModernBERT worker checks CUDA availability.
Use `check-nlp` to inspect the current setup during installation or troubleshooting.

For [Round 4](../../notebooks/model_training/cp_13/04_model_capacity.qmd),
set `QUALITATIVE_NLP_EXPANDABLE_SEGMENTS=1` on the launcher to pass
`PYTORCH_ALLOC_CONF=expandable_segments:True` to that CT worker only.
ModernBERT-large exhausted memory with the default allocator on the GTX 1080.
On December 28, 2026, `cp13-round4-large-small-004` passed with expandable
segments at batch size one, peak allocation 7,933,714,944 bytes and identical
probabilities after reload. Keep download metadata outside the flat snapshot.

## Frozen data and agreement

The study uses CP13 from `chat_monetary_growth_v1` and
`chat_monetary_growth_variance_30_video`. Targets are chat rows with a binary
archived label, a successful coded response, and no review flag. The study
freezes all eligible targets from three published runs. It keeps target text
plus prior chat and subtitle context separately as classifier inputs. The raw
request may also contain speaker, timestamp, or payment fields, which remain
in the study snapshot for provenance.

`study.json` records the codebook checksum, seed, source runs, and video split.
`private/examples.jsonl` contains the frozen model examples and the archived
labels. `blind_coding.csv` is an unlabeled sample of up to 100 eligible test
targets per talent, drawn without balancing on the archived decisions.
`private/human_reference.csv` holds the corresponding archived decisions.

## Execution on Proxmox NLP

Prepare the study on the analytics machine. Model work is dispatched by the
CP13 launcher to the SSH-authenticated `pve-nlp` node and then to CT 106
(`llm-inference-new`). The launcher verifies both names, and the worker
compares the frozen study checksum across machines before doing any model
work. The existing inference coordinator protects a run from cooperating
shutdowns. Model training and evaluation stop if the remote preconditions
fail. ModernBERT requires CUDA in the container.

Set `QUALITATIVE_NLP_CODE_ROOT` on the analytics machine to the absolute path
of the analytics repository checkout **inside CT 106**. The checkout should
contain this runner and a `.venv/bin/python` with the project's dependencies
and CUDA-capable PyTorch and Transformers for ModernBERT. In that checkout's
untracked `.env`, configure the DataLake mount using the maintained talent
root and processing policy settings. The service repository and model cache
mount default to `/opt/nlp-inference` and `/mnt/model-cache` inside CT 106.
`QUALITATIVE_NLP_SERVICE_ROOT` and `QUALITATIVE_NLP_CACHE_MOUNT` may be set in
the worker's `.env` if those two roots are mounted elsewhere.

The analytics machine needs a trusted SSH host key and noninteractive access
to `pve-nlp` with permission to invoke `pct exec`. The CT worker runs as the
configured container user, which needs access to the frozen study and write
access to the experiment directories.

Before a live command, the Python launcher checks authenticated Proxmox
SSH. If the host is unreachable, it sends Wake-on-LAN using
`INFERENCE_MACHINE_MAC` from the repository's local `.env`. By default the
launcher invokes `wakeonlan` on the analytics machine. To send the packet
from a Raspberry Pi on the NLP LAN, set
`INFERENCE_MACHINE_WAKE_SSH_TARGET` to its trusted SSH alias or
`user@host` and install `wakeonlan` there. The launcher waits for Proxmox,
starts CT 106 when stopped, and verifies the CT hostname before dispatch.
Set `INFERENCE_MACHINE_BOOT_TIMEOUT_SEC` to override the 180-second
readiness wait. Recorded notebook results can be read offline.

```bash
.venv/bin/python py_scripts/run/model_training/cp13.py train \
  --checkpoint "$MODERNBERT_CHECKPOINT_IN_CT106" \
  --context prior4 --model-run modernbert-base-prior4-001 --batch-size 1
.venv/bin/python py_scripts/run/model_training/cp13.py results \
  --model-run modernbert-base-prior4-001
```

Use `--context target-only` for the matched ModernBERT run without prior
rows. Use `train --tune --model-run <run-id>` for the TF-IDF validation
search. TF-IDF runs on CT 106's CPU. Each model selects its cutoff on
validation streams before evaluating held-out streams.

When repeating the small training test, use the command in the CP13 notebook
with a new run ID. It fits 16 training rows,
evaluates eight validation rows, and compares probabilities and decisions
after reloading the saved model. Its metrics are only for the small test.
Keep checkpoint files under the dedicated model tree and deploy the worker
version that supports the command before dispatching it.

## Experiment artifacts

For the CP13 construct, both CT 106 trees use the relative directory
`Models/qualitative-codes/affectionate-appraisal-and-thanks/experiments/<run-id>/`.
The service checkout stores the run manifest, metrics, and predictions. The
cache mirrors that path and holds `model/`. A published metadata directory
marks a completed run, and completed run IDs are preserved. Review and
deployment of a selected model are separate from training.

The notebook reads historical analytics CPU baselines from the frozen study's
`private/models/` directory. It retrieves new run metrics from CT 106 when
a remote model run ID is selected. It performs no model fitting or inference.

## Blind review desk

Start from the repository root with
`.venv/bin/python py_scripts/run/model_training/review.py`.
Open http://127.0.0.1:8765 on the analytics machine. For remote use, forward
8765 to the same local port in VS Code or use
`ssh -N -L 8765:127.0.0.1:8765 user@analytics-host` with your normal SSH target.
Keep this single-user app on loopback. Anyone with access to that port can
read and change the active review. A transient user unit called cp13-review
can be stopped with `systemctl --user stop cp13-review`. It expires at reboot.

The default reviewer is local. Use one process per reviewer and separate
browser profiles. For example, a second reviewer can run
`.venv/bin/python py_scripts/run/model_training/review.py --reviewer coder2 --port 8766`.
Reviewer IDs separate files but provide no authentication. For independent
coding, both people should lock the same batches before discussing results.

- `review_batches.py` selects validation only from cp13-v1. Seed 13 shuffles
  within talent, interleaves available rows and shuffles within each batch.
  Early batches of 30 contain ten per talent. Later batches exhaust smaller
  groups and the last may be partial. These batches are disjoint from one
  another but can include messages examined during prior troubleshooting.
- `review_server.py` serves `review.html` and `review.js`. Save a note with
  0, 1 or ?. Revisit unsure rows and resolve every label before locking.
  Locking permanently disables edits to that batch. Progress lives beside
  the study under `model_training/human_reviews/cp13-v1/<study SHA-256>/balanced-v1/<reviewer>/<batch>.json`.
  The file records ordered IDs, answers, notes, revision, lock status and
  any completed comparison. Browser storage remembers the batch number and context window.
- `review_compare.py` uses the authenticated worker launcher and troubleshooting
  checkout. Compare can wake CT 106. It sends IDs and binary decisions over
  SSH, verifies the study and aligns saved Round 3 control validation scores
  to frozen rows. CT 106 computes agreement at the saved threshold. Notes stay
  local. Retry after an outage without unlocking. No fitting or publication
  occurs. The app shows model and archive separately against the human, with
  undefined κ if both assign the same constant. This is exploratory evidence.
  Do not average batch κ or generalize the balanced sample to traffic prevalence.

To check a new setup, verify the first message and context load, code a row
in a practice reviewer profile, reload and revisit it, and confirm that
comparison stays hidden before locking. This interface currently supports
CP13 only. A new construct needs a frozen study, eligibility policy, rubric,
and matching prediction manifest with a locked cutoff.

### Speaker and context display

`review_context.py` reconstructs up to 20 consecutive earlier rows from the
original batch requests within the same validation stream. It verifies the
target and prior four against the frozen study. Chat handles and timestamps
come from the archive. Green shading marks earlier messages from the target
handle. Tan rows are stream subtitles without individual speaker attribution.

Choose 4, 8 (default), 12 or 20 **preceding** rows. The target is extra.
Scroll up inside the conversation for older rows. Each new decision records
the selected window at save time, available prior row count and speaker
display flag. Existing decisions without these fields used up to four
preceding rows with source labels alone. The desk does not track scrolling
or earlier window changes. For a matched study use one fixed setting across
reviewers and batches. Four matches the archived window. ModernBERT prior4
uses source and text without handles. Expanded human review changes the
available evidence and leaves model inputs and archived decisions untouched.

## Qualitative stream selection preview

Run `.venv/bin/python py_scripts/run/model_training/stream_catalog.py` from
the analytics checkout. The Apps loopback preview invokes it on demand.
This read-only Python entrypoint uses `stream_catalog.py` in this library
and `sql_queries/unified_db/qualitative/stream_selection.sql`. The analytics
checkout owns schema version 1. Output is JSON with a version and streams
array. Each unique video has an ID, title, channel code and name, UTC start
date (publication fallback), rounded minutes, subtitle presence, message
count, distinct nonempty user ID count, paid message count and amounts.
The amounts object groups positive payments by recorded currency label
with min, max, median and total. Currency labels may be ambiguous.
Only processing-allowed live streams with chat are included. No individual
messages or user IDs leave the query. The Apps preview owns filters and
browser selections. No training, publication or test assignment occurs here.

## Local Studio review

Use the Apps preview at http://127.0.0.1:8767/research-studio/qualitative
for a new single-reviewer study. The older CP13 desk on 8765 retains its
own samples and decisions. Both interfaces label subtitles by channel owner.
This does not establish who spoke in a collaboration or clip.

The preview calls `py_scripts/run/model_training/studio_review.py` once per
request with a JSON object on stdin and reads JSON on stdout. The analytics
checkout owns the studio-v1 format. Actions are list, count (dataset and split in config), create (config), open
(id and optional position), save (id, revision, index, value, note, start, end) and lock (id, revision).
The preview is for a trusted local machine only.

- `studio_sample.py` draws chat from archived cp13-v1 training or validation
  inputs or a saved selection's training or validation streams. The latter
  uses `sql_queries/unified_db/qualitative/studio_conversation.sql` for timed,
  nonblank chat and subtitles within a video. Equal timestamps sort by source
  then record ID. Balancing cycles through channels while they have messages.
  A new selection may overlap previous studies. Check historical exposure
  separately. Test groups are excluded within the selected dataset.
- `studio_splits.py` routes the new `mixed` queue. Sample the union of
  training and validation streams with the same seed and channel balancing.
  A small batch can contain just one group. Reserved test streams are
  excluded. Store roles by original item in sample.json and resolve them
  through the saved order, so repeats cannot shift later assignments.
  Existing single-group studies retain their original role and cursor.
  The desk hides item roles. Reports count locked first decisions by group
  in `bySplit` and measure reliability across both groups. Only validation
  positions enter comparison. Training inventory excludes protected streams.
  A training report also returns `members` keyed by video ID for inspection.
- `studio_review.py` stores order and batch boundaries in sample.json,
  messages and source keys in batch-<index>.json, and the configuration, rubric, notes, decisions and revision in review.json
  under the configured processed root at
  `model_training/human_reviews/studio-v1/<study-id>/`. The study lock is
  permanent in the app. Batch count defaults to one and can extend to the
  ceiling of eligible messages divided by batch size. Repeats add decisions
  within batches. Open returns one batch of context at a time, including
  when reading older single-file studies. A file lock serializes writes and stale revisions fail.
  Original and repeat positions have distinct answers. No labels are published,
  imported into training, or added to legacy reviews.
- `studio_reliability.py` spreads blind repeats across the queue after at
  least ten intervening originals (half the sample for studies under 20).
  Positions are seeded and separated in queue order. Manual navigation can
  shorten the delay. Use the first occurrence for primary labels. The lock
  report compares binary pairs with observed agreement and Cohen's kappa.
  Treat these as exploratory same-session checks. Small samples, memory,
  earlier exposure and manual navigation can affect agreement.

Run `.venv/bin/python -m unittest py_scripts.tests.test_studio_review`.
For UI verification, use a practice study, save an unsure note, resume,
resolve all positions, lock, and check agreement and read-only status.

### Studio host and storage checks

The Apps launcher reads `~/.config/sun-data-analytics/studio.config` and
passes resolved paths to Python. See the Apps README section “Move Research
Studio with the analytics container” for installation and cutover. Keep the
two checkouts together on the processing host. The Samba share supplies
data. CT 106 remains responsible for model training, inference and evaluation.

`studio_storage.py` uses the shared path helpers. The launcher runs
`py_scripts/run/model_training/studio_review.py --check-storage` to verify
the configured mount, readable raw root, existing lakehouse, writable
processed storage and optional study marker. It opens the catalog read-only.
`STUDIO_CHECK_STORAGE=1` repeats filesystem checks before each review and
catalog CLI invocation without opening a second database connection.
These checks cannot guarantee network filesystem locking or durability.
Check real save/reopen behavior in a disposable study during migration.
Run `.venv/bin/python -m unittest py_scripts.tests.test_studio_storage`
to exercise missing mounts, missing studies and output path isolation.

### Resume the original local CP13 desk in Studio

The one-time CLI option
`.venv/bin/python py_scripts/run/model_training/studio_review.py --import-local-cp13`
uses `studio_import.py` to rebuild the balanced-v1 validation order, verify
ordered IDs against the local review files and copy progress into a separate
studio-v1 study. It preserves locked answers, records the source batch files
including comparisons in original.json, and uses eight prior rows. It adds
no repeats. The first unanswered or unsure message becomes the resume point.
Re-running the command for the same source identity leaves Studio progress
untouched. The desks save independently after import. Verify the saved count,
read-only batches, and resume position before continuing in Studio.

### Background training monitor

The local review CLI accepts `enqueue` with the same confirmation, study ID
and revision as the CPU baseline below. `studio_jobs.py` starts a separate
CLI process with an inherited exclusive file lock. One job can run at a
time across studies. Launch from the analytics repository root. The default job runs the fixed CP13 CPU worker. The ModernBERT job below
uses a separate explicit confirmation. The worker calls the existing baseline, then
requests its comparison at the submitted revision. A changed study blocks
the comparison. New jobs never retry automatically.

The `jobs` action returns the ten latest job records. Each record lives
in the configured processed root under
`model_training/human_reviews/studio-jobs-v1/<UTC timestamp>.json`.
Events report local dispatch, CT verification or training, comparison and
outcome. Model artifacts and comparisons retain their existing locations.
The monitor survives a browser close. Stopping the local service can stop
the worker. If the lock is free and the last job is unfinished, the next
status check marks it interrupted. Verify CT 106 and its artifacts before
retrying. Test locally with
`.venv/bin/python -m unittest py_scripts.tests.test_studio_jobs`.

### Studio ModernBERT-base on CT 106

For the full CP13 mixed or validation study, `enqueue` accepts confirmation
`cp13-studio-modernbert-base` plus form settings. Require a locked validation
sample. `studio_encoder.py` verifies the rubric and frozen dataset, reads the
same training inventory as the UI and freezes the settings and human label
map in `<run>.inputs.json` inside the study. Automated runs use the checksum
of the original frozen study. The selected training source needs both
classes. Protected streams, conflicting labels and repeats cannot supply
human training examples. Keep inputs private.

`studio_jobs.py` dispatches `studio_encoder_worker.py` and the maintained
weighted epoch loop from `modernbert.py` over authenticated SSH. CT 106
checks the pinned base snapshot, storage and CUDA, and requires 5 GiB free
on the selected GPU before fitting. No automatic retry. The worker uses
four preceding rows, optional speaker prefixes and batch size one. The
automatic cutoff maximizes archived validation κ. With early stopping,
retain the best archived validation κ and stop after two unimproved epochs.
Otherwise keep the last epoch. The subsequent human comparison overlaps
these validation messages and is exploratory. The test split is excluded.

A new experiment ID identifies each submission. After verifying reloaded
validation predictions the worker publishes the standard CT artifacts and
Studio writes a `<run>.verified.json` receipt. The report lists the verified
iterations for that study and requests only saved validation predictions
for comparisons. If the study changed, reopen Model evaluation and compare
the saved run. Check epoch events, reload, manifest settings, locked count
and a second opening of the comparison before relying on a live run.
Run `.venv/bin/python -m unittest py_scripts.tests.test_studio_encoder`
for isolated tests without GPU use.

### Select messages for a Studio iteration

The optional `settings.sample` contains stream ID arrays for `train`,
`validation` and `test` and integer training counts `yes` and `no`.
`studio_sampling.py` verifies the frozen roles, protected streams and
available labels. It ranks unique training IDs by the SHA-256 of
`seed:item_id` within each class and takes the requested counts without
replacement. The snapshot stores the exact selected IDs and labels even
for an automated sample. The CT worker checks role membership, counts and
archived values before fitting. Balanced loss weights use the selected
sample. Older jobs without a plan retain their full-pool behavior.

Only the selected validation streams inform automatic cutoff and epoch
selection. After reload the model predicts across the complete validation
group so previous and new models can be compared on the same locked human
decisions. Test IDs record a prospective evaluation plan only. All test
streams remain reserved. No test outcomes enter this operation.
Run `.venv/bin/python -m unittest py_scripts.tests.test_studio_sampling`.

### Studio CPU baseline on CT 106

The local Model Training tab supports one real fixed run for the original
frozen CP13 validation study. The review CLI accepts action `baseline` with
study ID, current revision and explicit `confirm` equal to
`cp13-studio-tfidf-001`. The browser cannot supply code, paths, training
rows or parameters. `studio_baseline.py` dispatches a fixed Python program
through the existing authenticated worker command. The host and container
must already be online. No wake packet is sent by this action.

The worker checks storage, permissions and the frozen checksum, reserves
the NLP host, then fits the existing CPU TF-IDF logistic regression on
25,063 archived training labels from 18 streams. It uses the target and
up to four prior rows. The validation cutoff maximizes archived agreement
by kappa on 6,939 rows. Compare against locked human decisions separately
via the normal report action. No test scoring, human training, or promotion
occurs. The validation sample overlaps the cutoff selection data.

The model, manifest, metrics and validation scores live in the two existing
CT experiment trees. A repeated request verifies stored artifact checksums
and reuses the completed experiment. An incomplete run requires inspection.
Check `reload_verified`, validation counts and the observed human comparison.
Tests in `py_scripts/tests/test_studio_baseline.py` use mocked dispatch.

### Studio checkpoints, human reliability and saved-model comparison

The local `studio_review.py` CLI also accepts these JSON actions with the study
ID and current revision. Studio keeps these actions separate from publication.

- `list` returns summaries in most recently saved order. Earlier records use
  the latest available decision timestamp or study creation time. Opening a
  study leaves the ordering alone. Saves, locks, goals and archive changes
  update the study timestamp.
- `archive` sets a boolean archived flag on the selected study. It requires
  the current revision and preserves the queue, saved position, decisions
  and locks. Archived studies remain searchable and can be restored. This
  flag is independent of talent lifecycle and does not alter data collection.
- `criteria` saves optional model kappa, unique finalized line and positive
  decision targets with any/all logic, or manual completion with a reason.
  `studio_progress.py` keeps a timestamped criteria history and summarizes
  the study, timed repeat pairs, linked rechecks and cached comparisons.
  Older `target` requests remain compatible. No goal locks decisions.
- `library` uses `studio_library.py` for working revisions under
  `model_training/human_reviews/studio-library-v1/{drafts,catalog,cp13}/`
  in the processed root. Omit the key to read. Send the collection key,
  expected revision and complete items to save. Stale updates fail. Drafts
  are append-only. Dataset replacement and deletion preserve prior revisions.
  These recipes do not publish data or modify frozen studies.
- With `training: true`, a report also includes aggregate inventories from
  `studio_training.py` for the current study, frozen CP13 and saved recipes.
  Frozen automated labels require the matching rubric and snapshot. Human
  counts use finalized first decisions from training streams with the same
  rubric, source and selected training streams, including archived studies.
  Each stream and message pair counts once. Conflicting votes, blind rechecks
  and known held-out streams are excluded. Matching is scoped to Studio and
  the frozen split. Check earlier work separately for previous exposure.
  Combined mode shows each stage separately. No labels are published or fitted.
- `note` appends an observation to a saved model comparison. Send the
  study ID and revision, the exact comparison `sample` key from report
  history, the current note `count` and `text` of up to 4,000 characters.
  `studio_notes.py` verifies the comparison inside the study lock and
  atomically replaces `iteration-notes.json` in the same study directory.
  Entries retain UTC timestamps. The key includes the run variant and
  ordered reference decisions, so a different comparison has its own notes.
  Stale saves fail. Keep the draft, reload history and check before retrying.
  No review revisions, model outputs or CT jobs change. Back up the entire
  study folder when moving these notes. Verify with `test_studio_reports.py`.
- `checkpoint` locks one zero-based batch after every answer is binary.
  It permanently protects those answers, including the first four imported
  batches, without closing the remaining queue. The original full lock still
  requires all messages to be decided. Use a checkpoint for partial review.
- `recheck` uses `studio_recheck.py` to draw a specified count of locked
  first-pass messages without replacement. A new linked study freezes the
  sample, prior positions and labels with the original rubric and context.
  The API withholds the reference until the recheck is locked. The original
  study stays independent. Rechecks have no automatic waiting interval.
- `report` uses `studio_reports.py` to return consistency for locked pairs,
  plus available model results for eligible frozen CP13 validation studies.
  Only the first locked decision per source item enters model comparison.
  New validation decisions change the reference set. Previously cached reports remain
  in the study directory and only exact matches appear in the current view.

A report with a supported run name requests an uncached comparison through
`review_compare.py`. This can wake pve-nlp and uses SSH identity and mount
checks before CT 106 compares saved validation predictions with the supplied
IDs and binary decisions. No fitting, new inference, or test split is involved.
The worker verifies the study checksum, manifest and complete alignment of
validation rows. It receives no notes. The returned review comparison is
cached as `comparison-<key>.json` alongside the study with run, manifest
checksum, threshold, metrics and aligned decisions. The key includes source
checksum, run variant, ordered IDs and labels. Treat these files as private.
Run manifests, model files and original predictions remain on CT 106.
The UI requests a checkpoint before a comparison. Retry a failed comparison
with the updated revision. A human-only report skips model access. New
comparisons include CT-computed batch metrics alongside cumulative metrics.
Existing snapshots stay unchanged. Their model training counts are shown
only for previously verified manifest checksums.

Review Desk sends `run=latest` for its optional lock-and-evaluate action.
The report resolves this to the newest verified ModernBERT run in this
study, falling back to Round 4 at its manifest cutoff. Manual comparisons
in Model Evaluation leave this choice unchanged.

Round 3 uses probability and the manifest threshold. Round 4 uses
diagnostic_probability. Its manifest threshold is 0.11. The separate
`cp13-round4-large-002@sweep` view uses 0.10906197875738144 from the
29 December 2026 CP13 comparison. Both use the same Round 4 scores.
The archive supplies a separate baseline. Human decisions are the reference.
These comparisons are exploratory because validation rows were reused and
the reviewer and models may have seen different context.

Run `.venv/bin/python -m unittest py_scripts.tests.test_studio_review py_scripts.tests.test_studio_reports py_scripts.tests.test_studio_splits`.
Use a temporary practice study to test checkpoint locks and linked rechecks.
Never create practice decisions in a live study.
