"""Exercise storage safety using a disposable layout and simulated mount state."""

import os
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from py_scripts.lib.model_training import studio_storage


class StorageTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.base = Path(folder.name).resolve()
        self.raw = self.base / "Talent_data"
        self.raw.mkdir()
        self.db = self.raw / "catalog.duckdb"
        self.db.touch()
        self.output = self.base / "Processed"
        self.output.mkdir()
        for mock in (
            patch.dict(os.environ, {"STUDIO_DATA_MOUNT": str(self.base), "STUDIO_VERIFY_STUDY": ""}),
            patch.object(studio_storage, "default_talent_root", return_value=self.raw),
            patch.object(studio_storage, "processed_root", return_value=self.output),
            patch.object(studio_storage, "unified_database_path", return_value=self.db),
        ):
            mock.start()
            self.addCleanup(mock.stop)

    def test_existing_directory_cannot_substitute_for_mount(self):
        with self.assertRaisesRegex(ValueError, "not mounted"):
            studio_storage.check_storage()

    @patch.object(studio_storage, "mounted", return_value=True)
    def test_missing_study_does_not_create_a_new_workspace(self, _mounted):
        self.assertEqual(studio_storage.check_storage()["database"], str(self.db))
        os.environ["STUDIO_VERIFY_STUDY"] = "a" * 32
        with self.assertRaisesRegex(ValueError, "saved study"):
            studio_storage.check_storage()
        self.assertEqual(list(self.output.iterdir()), [])

    @patch.object(studio_storage, "mounted", return_value=True)
    def test_reject_misdirected_output(self, _mounted):
        for wrong in (self.raw, self.base.parent):
            with patch.object(studio_storage, "processed_root", return_value=wrong):
                with self.assertRaises(ValueError):
                    studio_storage.check_storage()
