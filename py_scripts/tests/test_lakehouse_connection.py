"""Exercise independent readers without opening the configured database."""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import duckdb

from py_scripts.lib.lakehouse_connection import connect_lakehouse


class LakehouseConnectionTests(unittest.TestCase):
    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.path = Path(directory.name) / "fixture.duckdb"

    def test_short_writer(self):
        self.check_release([sys.executable, "-B", "-c", """
import sys
from py_scripts.lib.lakehouse_connection import connect_lakehouse
with connect_lakehouse(sys.argv[1]) as con:
    assert con.execute("select value from sample").fetchone() == (42,)
""", str(self.path)], "DuckDB reader blocked")

    @unittest.skipUnless(shutil.which("Rscript"), "Requires the R dashboard environment")
    def test_dashboard_reader(self):
        self.check_release(["Rscript", "--vanilla", "-e", """
source("r_scripts/lib/duckdb/db_connect.R")
con <- dashboard_connect_reader(Sys.getenv("TEST_LAKEHOUSE"))
stopifnot(DBI::dbGetQuery(con, "select value from sample")$value == 42)
DBI::dbDisconnect(con, shutdown = TRUE)
"""], "Dashboard DuckDB lock conflict")

    def check_release(self, command, conflict):
        writer = connect_lakehouse(self.path, read_only=False)
        self.addCleanup(writer.close)
        writer.execute("create table sample as select 42 as value")
        with subprocess.Popen(
            command, stderr=subprocess.PIPE, text=True,
            env=dict(os.environ, TEST_LAKEHOUSE=str(self.path), TZ="UTC"),
        ) as child:
            messages = []
            for line in child.stderr:
                messages.append(line)
                if conflict in line:
                    writer.close()
                    break
            _, errors = child.communicate(timeout=15)
            self.assertIn(conflict, "".join(messages))
            self.assertEqual(child.returncode, 0, errors)

    def test_no_retry_for_missing_database_or_writer(self):
        with patch("py_scripts.lib.lakehouse_connection.time.sleep") as sleep:
            with self.assertRaises(duckdb.IOException):
                connect_lakehouse(self.path)
            with patch("duckdb.connect", side_effect=duckdb.IOException("Conflicting lock")):
                with self.assertRaises(duckdb.IOException):
                    connect_lakehouse(self.path, read_only=False)
            sleep.assert_not_called()
