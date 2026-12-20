"""Exercise service inference without connecting to systemd or the lakehouse."""

import unittest

from py_scripts.lib.pipeline_status import snapshot, TIMER, UNITS


class StatusTest(unittest.TestCase):
    def setUp(self):
        self.units = {name + ".service": {"ActiveState": "inactive"} for name in UNITS.values()}
        self.units[TIMER] = {"ActiveState": "active"}
        self.main = self.units[UNITS["nightly"] + ".service"]
        self.main.update(
            InactiveExitTimestamp="Sat 2026-12-19 05:00:03 UTC",
            InactiveEnterTimestamp="Sat 2026-12-19 06:34:52 UTC",
            Result="success",
        )

    def test_completion_proves_only_required_stages(self):
        stages = snapshot(self.units, {}, 1)["stages"]
        self.assertEqual(stages["postgres"]["state"], "Completed")
        self.assertEqual(stages["handoff"]["state"], "Unknown")
        self.assertEqual(stages["nightly"]["end"] - stages["nightly"]["start"], 5689)

    def test_failed_new_run_cannot_reuse_last_success(self):
        prior = snapshot(self.units, {}, 1)
        self.main.update(InactiveExitTimestamp="Sun 2026-12-20 05:00:03 UTC", ActiveState="failed")
        stages = snapshot(self.units, prior, 2)["stages"]
        self.assertEqual(stages["nightly"]["state"], "Failed")
        self.assertEqual(stages["postgres"]["state"], "Unknown")
