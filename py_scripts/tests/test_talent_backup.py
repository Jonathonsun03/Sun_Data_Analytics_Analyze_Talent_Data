"""Safety checks with isolated paths and no production writes."""

import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import Mock, patch

from py_scripts.lib import backup_status, postgres_backup, talent_backup


class BackupTests(unittest.TestCase):
    def test_mount_guard(self):
        for path in [Path("/"), Path("/missing-talent-backup-mount")]:
            with self.assertRaises(RuntimeError):
                talent_backup.require_destination(path)

    def test_busy_worker(self):
        with patch("subprocess.check_output", return_value="activating"):
            with self.assertRaisesRegex(RuntimeError, "Deferred"):
                talent_backup.require_idle()

    def test_failed_unit_must_be_stopped(self):
        state = "ActiveState=failed\nMainPID=0\nControlPID=0\nTasksCurrent="
        with patch("subprocess.check_output", side_effect=[
            "failed", state + "[not set]", "inactive", "inactive", "inactive",
        ]):
            talent_backup.require_idle()
        with patch("subprocess.check_output", side_effect=["failed", state + "1"]):
            with self.assertRaisesRegex(RuntimeError, "Deferred"):
                talent_backup.require_idle()

    def test_upcoming_writer(self):
        def status(command, **kwargs):
            if "list-timers" not in command:
                return "inactive"
            return json.dumps([{"next": 1250_000_000, "unit": "writer.timer"}])

        with patch("subprocess.check_output", side_effect=status), patch("time.time", return_value=1000):
            talent_backup.require_idle()
            with self.assertRaisesRegex(RuntimeError, "writer.timer"):
                talent_backup.require_idle(before_lakehouse=True)

    def test_wal_prevents_copy(self):
        with tempfile.TemporaryDirectory() as directory:
            db = Path(directory) / "sample.duckdb"
            db.touch()
            db.with_suffix(".duckdb.wal").touch()
            target = db.with_name("copy.duckdb")
            with self.assertRaisesRegex(RuntimeError, "WAL"):
                talent_backup.capture(db, target)
            self.assertFalse(target.exists())

    @patch.object(postgres_backup, "verify_postgres")
    def test_postgres_full_restore_scope(self, verify):
        with tempfile.TemporaryDirectory() as tmp:
            processed = Path(tmp).resolve()
            manifest = processed / "evidence.json"
            manifest.write_text('{"catalog.videos": {}}')
            postgres_backup.verify_full_postgres(processed, json.loads(manifest.read_text()))
            verify.assert_not_called()

            def capture(directory):
                (directory / postgres_backup.ARCHIVE).touch()
                (directory / postgres_backup.COUNTS).write_text("{}")

            with patch.object(postgres_backup, "capture_postgres", capture), patch(
                "shutil.disk_usage", return_value=Mock(free=50 * 2**30)
            ):
                with postgres_backup.full_snapshot_postgres(processed, manifest):
                    evidence = json.loads(manifest.read_text())
                    directory = processed / evidence["postgres_directory"]
                    postgres_backup.verify_full_postgres(processed, evidence)
                    verify.assert_called_once_with(directory)
                    self.assertEqual(evidence, {"catalog.videos": {}})
            self.assertFalse(directory.exists())
            with self.assertRaisesRegex(RuntimeError, "Missing"):
                postgres_backup.verify_full_postgres(processed, json.loads(manifest.read_text()))

    def test_failed_attempt_preserves_success(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            logs = root / "Processed" / "Logs"
            logs.mkdir(parents=True)
            with patch.object(backup_status, "default_talent_root", return_value=root / "Talent_data"):
                backup_status.publish(snapshot="verified", result="Checked")
                backup_status.publish(result="Failed or deferred")
            status = json.loads((logs / "talent-backup.json").read_text())
            self.assertEqual(status["snapshot"], "verified")
            self.assertEqual(status["result"], "Failed or deferred")

    @patch.object(backup_status, "publish")
    def test_retention_scope(self, publish):
        for enabled in (False, True):
            restic = Mock(return_value='[{"short_id":"example","time":"2026-12-13"}]')
            backup_status.finish(restic, enabled=enabled)
            forget = restic.call_args_list[1].args
            self.assertEqual(forget[:3], ("forget", "--tag", "talent"))
            self.assertNotIn("lakehouse", forget)
            self.assertEqual("--prune" in forget, enabled)
            self.assertEqual("--dry-run" in forget, not enabled)
            if enabled:
                restic.assert_called_with("check")
