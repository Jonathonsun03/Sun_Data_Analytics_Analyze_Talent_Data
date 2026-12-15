# Subtitle cleaning runner rules

- The GPU pilot requires explicit opt-in, two or three exact never-published IDs, the standard wrapper lock and stop marker, a bounded runtime, and a loopback FullStop endpoint.
- Reject force, retry-failed, alternate selection filters, existing publications, and ambiguous or oversized tracks. Honor talent processing pauses and the collection marker.
- Compare serial and split output on the same bounded excerpts before attempting full-track publication. A failed or unequal comparison aborts the pilot.
- Only use the standard full-track pipeline to publish derived sentences and record attempts. Leave the schedule and service configuration unchanged.

## Scheduled handoff

- Preserve the successful nightly handoff and cooperative stop. At 1:00 p.m. Eastern, stop admitting new videos and let the active video finish and publish. The runner must wake and reserve the inference service before opening the FullStop tunnel.
- Allow at most one lookahead track and no simultaneous writes for sibling tracks of the same video. Keep the canonical parent-side publisher.
- Require the dedicated GPU worker and fail visibly rather than silently changing scheduling modes.
