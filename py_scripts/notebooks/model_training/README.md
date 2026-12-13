# Qualitative code model training

[Pre-modeling checks](pre_modeling.qmd) walks through preparing and auditing a
frozen whole-stream study, with CP13 as the worked example. The read-only audit
accepts another construct's compatible frozen study. The current preparation
and launch commands are specific to CP13.

1. [CP13 Round 1 · Baseline and Context Comparison](cp_13/01_baseline_and_context.qmd)
   records the frozen split, TF-IDF benchmarks, and matched ModernBERT runs.
2. [CP13 Round 2 · Validation and Error Audit](cp_13/02_validation_and_error_audit.qmd)
   compares stream counts and saved cutoffs, then samples disagreements with the archive.
3. [CP13 Round 3 · Targeted Training Examples](cp_13/03_targeted_training_examples.qmd)
   compares two [training example sets](cp_13/training_examples/README.md) against one shared control.

Each QMD renders without executing model work or connecting to CT 106. Use
the cells and saved run IDs within each round to repeat the analysis.

The [CP13 runner](../../run/model_training/cp13.py) prepares study data and
dispatches Proxmox NLP experiments. The [implementation guide](../../lib/model_training/README.md)
describes the runtime, storage, and launcher. Its [Proxmox NLP capability audit](../../lib/model_training/README.md#proxmox-nlp-capability-audit)
records the verified hardware and environment and explains when to repeat a test.
