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
