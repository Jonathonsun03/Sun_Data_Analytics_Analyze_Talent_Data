# CP13 training example sets

Both TOMLs select archived rows from the same 12 training streams in
`cp13-v1`. Each file contains eight archived positives and eight archived
negatives per talent. The two sets contain distinct item IDs. The TOMLs store
IDs and label groups. The frozen study supplies the message text and context.

| Config | Distinction | Frozen set | Weighted run |
| --- | --- | --- | --- |
| [01 · Praise recipient](01_praise_recipient.toml) | Praise directed at the streamer or community versus similar wording about something else. | `cp13-round3-001-contrasts` | `cp13-round3-001-weighted` |
| [02 · Target appreciation vs. context](02_target_appreciation_vs_context.toml) | Appreciation in the target message versus appreciation in preceding messages around a neutral target. | `cp13-round3-002-contrasts` | `cp13-round3-002-weighted` |

The [Round 3 notebook](../03_targeted_training_examples.qmd) compares both
weighted fits against `cp13-round3-001-control`. Each fit starts from the same
base checkpoint and trains on the same rows with the same settings. A weighted
fit gives its selected rows 2× weight. Both TOMLs remain editable inputs. The
notebook freezes a named snapshot under `Processed/model_training/` before
the worker reads it. Use a new frozen-set name and run ID when revising a set
that has already been used.
