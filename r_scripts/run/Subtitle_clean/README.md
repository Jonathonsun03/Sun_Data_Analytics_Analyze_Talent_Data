# GPU pilot

Run only while the normal backfill is idle. The standard wrapper takes its normal lock and exposes the dashboard's cooperative stop control.

Use a temporary loopback-only worker serving the pinned production FullStop model on the GTX 1060, with an SSH tunnel into the analytics container. Confirm that the worker's health response identifies the 1060, and confirm that the existing speaker service is using the GTX 1080. Export the following settings for one invocation only:

```bash
SUBTITLE_GPU_PILOT_IDS=ID_ONE,ID_TWO \
SUBTITLE_GPU_PILOT_URL=http://127.0.0.1:18000/v1/punctuate \
bash bin/linux/subtitles/run_subtitle_sentence_backfill.sh --execute --max-runtime-sec 5400
```

Select two or three exact IDs. Each must have exactly one eligible track of at most 4,000 raw rows, and no previously published sentence rows. Do not combine the pilot with force, retry-failed, other selection limits, or disabled speaker inference.

Each timed pass reconstructs the first 48 raw cues of the same tracks using normal block sizing. The reference processes serially on the existing endpoint. The split pass runs FullStop on the 1060 and overlaps the next excerpt with speaker inference on the 1080. It compares source checksums, sentence text and timing, original and inferred speaker breaks, and the punctuation model. A difference aborts before full-track publication. Excerpts use private scratch checkpoints and never write to the lakehouse.

With parity established, the full-track split pass uses the normal checkpoint and publication path. One future track may be prefetched in memory. Full tracks still pass canonical word and source-checksum validation. The excerpt comparison establishes sample parity and is not a full-track equivalence check. The dashboard shows the full-track attempts during publication; the journal shows both benchmark passes and per-track punctuation time. Record worker warm-up separately, along with the timer output, GPU memory telemetry, parity, and publication results.

Stop the isolated worker and tunnel after the pilot. Keep these rules synchronized with the library and runner `AGENTS.md` files.
## Recreate the isolated worker

On the NLP container, save the following as `/tmp/fullstop-gpu-pilot.py`. It imports the installed service's pinned model manager and exposes only punctuation and health on loopback.

```python
import sys
import torch
import uvicorn
from fastapi import FastAPI
sys.path.insert(0, "/opt/nlp-inference/python/lib")
from nlp_inference.api import app as service_app
from nlp_inference.model_manager import PUNCTUATION_MODEL_ID
from nlp_inference.schemas import PunctuationRequest, PunctuationResponse
if torch.cuda.device_count() != 1 or "1060" not in torch.cuda.get_device_name(0):
    raise RuntimeError("FullStop pilot requires an isolated GTX 1060")
manager = service_app.state.model_manager
app = FastAPI()
@app.post("/v1/punctuate", response_model=PunctuationResponse)
def punctuate(request: PunctuationRequest):
    return PunctuationResponse(model=PUNCTUATION_MODEL_ID, text=manager.restore_punctuation(request.text))
@app.get("/health")
def health():
    return {"device": torch.cuda.get_device_name(0), "peak_allocated_mib": round(torch.cuda.max_memory_allocated()/2**20,1), "peak_reserved_mib": round(torch.cuda.max_memory_reserved()/2**20,1)}
uvicorn.run(app, host="127.0.0.1", port=18000)
```

Find the GTX 1060 UUID with `nvidia-smi --query-gpu=name,uuid --format=csv`. Start the temporary process as the service user with `CUDA_VISIBLE_DEVICES` set to that UUID, from `/opt/nlp-inference`:

```bash
set -a
source config/environment
set +a
CUDA_VISIBLE_DEVICES=GPU-REPLACE-WITH-GTX-1060-UUID .venv/bin/python /tmp/fullstop-gpu-pilot.py
```

Keep the production API on port 8000. On the analytics container, open the tunnel with `ssh -N -L 127.0.0.1:18000:127.0.0.1:18000 user@nlp-container`. Verify `curl -fsS http://127.0.0.1:18000/health` before running the wrapper. Use the production API journal and `nvidia-smi` to confirm the Qwen worker's device. Keep the tunnel and FullStop worker alive until the wrapper exits, then stop both test processes.

## Initial verification

- The first live sample used `0qA8_sn-pWE` and `fE_Qr0H3ea0`. Both had zero published sentence rows on selection and contained 3,212 and 3,330 raw cues.
- The isolated worker restored punctuation for a synthetic 192-word block. The cold request took 19.89 seconds. Peak CUDA allocation was 2,150.5 MiB and peak reserved memory was 2,174.0 MiB. These are smoke-test measurements.
- The normal backfill runtime limit and schedule are used whenever the two pilot environment variables are absent.

- The serial reference took 144.58 seconds across both 48-cue excerpts. The two-GPU pass took 50.55 seconds. Both matched in source checksum, sentence text and timing, original speaker breaks, inferred speaker IDs, and punctuation model.
- The serial pass ran first on the existing service and paid model-switch overhead. The dedicated GTX 1060 worker had already been warmed by the smoke request and the GTX 1080 kept Qwen resident during the split pass. The comparison includes these operational differences and does not establish steady-state full-video throughput.
- Existing subtitle control, checkpoint/resume, and speaker-turn regression tests passed. Explicit speaker breaks were verified by the existing speaker-turn fixture. The live comparison used previously unpublished tracks.
- The full-track pass saved all 124 validated punctuation blocks for the first video in the canonical checkpoint directory before starting speaker inference. Prefetched work becomes durable when the full-track runner validates each block.

## Scheduled two-GPU handoff

The systemd service starts immediately after successful nightly dashboard publication.
After a nightly command failure, the fallback can use the last committed DuckDB
backlog. Its results wait for the next normal PostgreSQL publication. With
`SUBTITLE_BACKFILL_STOP_AT_2PM_ET=true`, it stops starting videos at
2:00 p.m. Eastern, including during backlog catch-up. The active video can
finish inference and publication after the cutoff. A catch-up launch after the cutoff
skips processing for the day. The service uses the `America/New_York` time zone
year-round and leaves systemd's start timeout unlimited so publication can finish.
The dashboard stop control remains available throughout the run.

The scheduled worker retries GPU readiness timeouts, tunnel and reservation
failures, and failed inference health checks after 5 and then 15 minutes.
Each attempt releases the previous inference session, reselects pending tracks
and reuses validated checkpoints. No retry starts at or after the cutoff.
A dashboard stop interrupts the wait. A bad track with healthy inference,
a database failure or an invalid configuration does not trigger this loop.
Check the user service journal for the reason and delay. If the retries run
out, previously committed tracks still qualify for mixed-batch publication
on the normal handoff.

The runner returns 10 for a finalized mixed batch with committed tracks and
failed attempts. The [scheduled handoff](../../../bin/linux/subtitles/README.md)
accepts this code for PostgreSQL publication. The run remains marked failed
in DuckDB so operators can review the affected videos.

The service sets `SUBTITLE_BACKFILL_TWO_GPU=true`. Manual runs use the serial
path by default. Use the standard wrapper for both modes to apply the run lock
and dashboard stop control.

On CT 106, `sun-data-fullstop.service` loads the pinned FullStop model on the GTX
1060. It listens only on loopback port 18001. The runner opens a temporary
host-key-verified SSH tunnel after the normal Wake-on-LAN and NLP readiness
checks. Install `py_scripts/run/subtitle_fullstop_worker.py` under
`/opt/nlp-inference/`, the unit from `config/systemd/`, and set
`CUDA_VISIBLE_DEVICES` to the GTX 1060 UUID in
`/etc/nlp-inference/fullstop-gpu.env`. The existing NLP service handles Qwen
speaker inference on the GTX 1080. Speaker comparisons use a 10-sentence
window, with four sentences on each side of the pair when available. The
speaker checkpoint identity includes this window size. Keeping FullStop in
its own process avoids
evicting Qwen between transcript stages. Other workloads using the shared Qwen
service can still cause model eviction.

One FullStop child saves validated punctuation blocks in the canonical checkpoint
file. While the parent processes speaker breaks and publishes the previous track,
the child can punctuate one distinct subsequent video. The parent owns DuckDB
connections and publication. It rereads and validates the checkpoint before
speaker inference, and rechecks the source checksum before publishing. The two
stages never write the same video's checkpoint concurrently. At 2 p.m. Eastern the
runner closes admission to new lookahead work. A prefetched video awaiting its
turn stays queued for the next run and retains its saved blocks. A missing GPU
worker fails visibly.

The diagnostics dashboard reads two token-scoped stage snapshots on the existing
control mount. It reports FullStop block counts, Qwen sentence-boundary counts,
and publication status. It ignores records from earlier runs.

To revert the daily service to serial mode temporarily, override
`SUBTITLE_BACKFILL_TWO_GPU=false` on `sun-data-subtitle-backfill.service` and
reload the user manager. The handoff and published data use the same schedule
and schema in either mode.
