"""Protocol and isolated round-trip checks. No live writer or remote service calls."""
import hashlib
import io
import json
import os
from pathlib import Path
import shutil
import tempfile
import unittest
from unittest.mock import patch

import duckdb

from py_scripts.lib.subtitle_exchange import claims, protocol, publication, server


def packet(manifest, parts, code):
    header = {key: manifest[key] for key in ("v", "id", "source_sha256", "db_sha256")}
    header.update(exit=code, parts=[
        dict(table=name, bytes=len(data), sha256=hashlib.sha256(data).hexdigest())
        for name, data in zip(protocol.TABLES, parts)
    ])
    return json.dumps(header).encode() + b"\n" + b"".join(parts)


class ReceiverTest(unittest.TestCase):
    def setUp(self):
        self.root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.req = "1" * 32
        self.job = self.root / self.req
        self.job.mkdir()
        self.m = dict(v=1, id=self.req, source_sha256="2" * 64, db_sha256="3" * 64,
                      video_id="one", channel_id="two", talent_code="abc")
        self.claims = claims.Claims(self.root, self.root / "test.duckdb", self.root)
        self.claims.control.mkdir(parents=True)
        protocol.write(self.claims.owner, self.req)
        protocol.write(self.job / "manifest", self.m)

    def test_dispatch(self):
        for command in ["", "subtitle-v1 status 123", "subtitle-v1 shell " + self.req,
                        "subtitle-v1 claim " + self.req + " extra"]:
            self.assertIsNone(protocol.COMMAND.fullmatch(command))
        self.assertEqual(self.claims.claim(self.root / ("2" * 32)), "busy")
        self.assertEqual(self.claims.claim(self.job), self.m)

    def test_corruption(self):
        data = packet(self.m, [b"ok"] * 4, 0)
        for bad in [data[:-1], data+b"x", data[:-1]+b"X", data.replace(b"ops.",b"bad.")]:
            with tempfile.TemporaryDirectory() as wd, self.assertRaises(ValueError):
                protocol.packet(io.BytesIO(bad), Path(wd), self.m)

    def test_cancel(self):
        key = "a" * 36
        protocol.write(self.claims.control / "stop.request", key + "\nrequested_at_utc=now")
        payload = dict(active=key, stages=[])
        self.assertEqual(self.claims.status(self.job, payload), "cancel")
        protocol.write(self.claims.control / "stop.request", "other")
        self.assertEqual(self.claims.status(self.job, payload), "cancel")
        protocol.write(self.job / "receipt", {"state": "superseded"})
        self.claims.finish(self.job)
        self.assertEqual(claims.token(self.claims.control / "stop.request"), "other")
        self.assertFalse((self.claims.control / "active").exists())

    def test_both_recoveries_required(self):
        self.claims.owner.unlink()
        with patch.object(claims, "blocked", return_value=False), \
             patch.object(publication, "available", return_value=True), \
             patch.object(claims, "prepare") as build:
            self.assertEqual(self.claims.claim(self.root / ("b" * 32)), "busy")
            build.assert_not_called()

    def test_source_change_blocks_publication(self):
        data = self.root / "sample.duckdb"
        protocol.write(self.job / "track.json", self.m)
        protocol.write(self.job / "baseline.json", ["old"])
        with duckdb.connect(str(data)) as conn:
            conn.execute("CREATE SCHEMA ops")
            conn.execute("""CREATE TABLE ops.subtitle_backfill_attempts(
                attempt_id VARCHAR,batch_pipeline_run_id VARCHAR,publication_pipeline_run_id VARCHAR,
                status VARCHAR)""")
        with duckdb.connect(str(self.root / "delta.duckdb")) as conn:
            conn.execute("CREATE TABLE empty_table(v INTEGER)")
        with patch.object(publication, "baseline", return_value=["new"]), \
             patch.object(publication, "_apply") as apply:
            state = publication.commit(data, self.job, self.root, {"attempt": "x"}, lambda: True)
            self.assertEqual(state, "superseded")
            apply.assert_not_called()

    @unittest.skipUnless(os.getenv("SDA_TEST_SUBTITLE_FIXTURE"), "requires isolated pilot files")
    def test_roundtrip(self):
        fixture = Path(os.environ["SDA_TEST_SUBTITLE_FIXTURE"])
        snap = self.job / "snapshot.duckdb"
        shutil.copyfile(fixture / snap.name, snap)
        shutil.copyfile(snap, self.claims.database)
        m = protocol.read(fixture / "track.json")
        protocol.write(self.job / "track.json", m)
        self.m.update(m, db_sha256=protocol.digest(snap), bytes=snap.stat().st_size, state="ready")
        protocol.write(self.job / "manifest", self.m)
        with duckdb.connect(str(snap), read_only=True) as conn:
            protocol.write(self.job / "baseline.json", publication.baseline(conn, m))
        out = io.BytesIO()
        self.enterContext(patch.object(claims, "allowed", return_value=True))
        self.enterContext(patch.object(server, "blocked", return_value=False))
        self.enterContext(patch.object(publication, "available", return_value=True))
        server.dispatch(self.claims, "snapshot", self.job, None, out)
        self.assertEqual(out.getvalue(), snap.read_bytes())
        self.assertEqual(self.claims.status(self.job, dict(active=None, stages=[])), "run")
        data = packet(self.m, [(fixture/f"{i}.parquet").read_bytes() for i in range(1,5)], 0)
        with patch.object(publication, "reconcile", side_effect=TimeoutError):
            with self.assertRaises(TimeoutError):
                server.submit(self.claims, self.job, io.BytesIO(data))
        self.assertFalse((self.job / "receipt").exists())
        with patch.object(publication, "reconcile"):
            reply = server.submit(self.claims, self.job, io.BytesIO(data))
        self.assertEqual(reply["state"], "committed")
        self.assertEqual(reply["sha256"], hashlib.sha256(data).hexdigest())
        self.assertEqual(reply, server.submit(self.claims, self.job, io.BytesIO(data)))
        with self.assertRaises(ValueError):
            server.submit(self.claims, self.job, io.BytesIO(b" " + data))
        with duckdb.connect(str(self.claims.database), read_only=True) as conn:
            for table in protocol.TABLES:
                with duckdb.connect(str(fixture / "pilot.duckdb"), read_only=True) as other:
                    self.assertEqual(conn.sql("FROM "+table+" ORDER BY ALL").fetchall(),
                                     other.sql("FROM "+table+" ORDER BY ALL").fetchall())
