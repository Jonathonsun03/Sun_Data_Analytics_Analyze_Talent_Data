# Qualitative code model training

[Pre-modeling checks](pre_modeling.qmd) walks through preparing and auditing a
frozen whole-stream study, with CP13 as the worked example. The read-only audit
accepts another construct's compatible frozen study. The current preparation
and launch commands are specific to CP13.

[cp13.qmd](cp_13/cp13.qmd) is the self-contained record of the CP13 fine-tuning
decisions. It follows the CP13 study as a teaching example, with the scripts,
recorded results, and reasoning behind each decision. The worked metric
example uses the displayed confusion counts. The artifact audit reads saved
study data and predictions. Rendering the QMD displays the code and results
without executing model work or connecting to CT106.

The [CP13 runner](../../run/model_training/cp13.py) prepares study data and
dispatches Proxmox NLP experiments. The [implementation guide](../../lib/model_training/README.md)
describes the runtime, storage, and launcher. Its [Proxmox NLP capability audit](../../lib/model_training/README.md#proxmox-nlp-capability-audit)
records the verified hardware and environment and explains when to repeat a test.
