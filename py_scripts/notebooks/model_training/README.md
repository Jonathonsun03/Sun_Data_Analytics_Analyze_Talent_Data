# Qualitative code model training

## Resume the CP13 Review Desk

1. Open the [Review Desk](http://127.0.0.1:8765/) in the same browser
   profile. With VS Code Remote SSH, open **Ports → Forward a Port**, enter
   **8765**, and use local port 8765. Keep the port private.
2. Check that the header shows reviewer `local`. The browser remembers the
   batch and context window. If you changed browsers, choose your batch
   under **Sample** and check **Prior rows**. Saved answers live in the
   DataLake. The desk opens the first unanswered or unsure item in the batch.
3. Press **0** for no, **1** for yes or **?** for unsure. Notes save with
   the decision. Wait for **Saved to DataLake** before closing the tab.
   You can pause without locking. **Lock decisions** permanently ends editing
   for that batch and enables **Compare on CT 106**.

### If the page won't open

The background service expires at reboot. In the analytics machine's
terminal, check whether it is running.

```bash
systemctl --user is-active cp13-review
```

If active, check port forwarding. If inactive or missing, run the following
to bring it back in the background with the same reviewer and saved data.

```bash
cd ~/sun_data_analytics_projects/Sun_Data_Analytics_Analyze_Talent_Data
systemd-run --user --unit=cp13-review --collect --working-directory="$PWD" \
  "$PWD/.venv/bin/python" py_scripts/run/model_training/review.py --reviewer local
```

Wait a few seconds, then reopen the desk. See the
[review guide](../../lib/model_training/README.md#blind-review-desk)
for storage, SSH forwarding and additional reviewers.

## Training notebooks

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
4. [CP13 Round 4 · Model capacity](cp_13/04_model_capacity.qmd)
   tests ModernBERT-large against the unweighted control and describes how
   to separate model errors from coding disagreements for future constructs.

Each QMD renders without executing model work or connecting to CT 106. Use
the cells and saved run IDs within each round to repeat the analysis.

The [CP13 runner](../../run/model_training/cp13.py) prepares study data and
dispatches Proxmox NLP experiments. The [implementation guide](../../lib/model_training/README.md)
describes the runtime, storage, and launcher. Its [Proxmox NLP capability audit](../../lib/model_training/README.md#proxmox-nlp-capability-audit)
records the verified hardware and environment and explains when to repeat a test.
