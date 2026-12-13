"""One loopback Quack owner for an isolated copy of the synthetic dashboard."""

from contextlib import contextmanager
import secrets
import shutil
import tempfile
from pathlib import Path

from py_scripts.lib.utils.paths import processed_root


@contextmanager
def demo_service(extension: Path, port: int):
    """Yield the owning connection and private settings for child processes."""
    import duckdb

    if duckdb.__version__ != "2.0.1" or not 1024 <= port <= 65535:
        raise ValueError("Expected DuckDB 2.0.1 and an unprivileged port")
    extension = extension.resolve(strict=True)
    source = processed_root() / "Dashboard_demo" / "JohnnySuncakes_demo.duckdb"
    if source.is_symlink() or Path(f"{source}.wal").exists():
        raise ValueError("Use the closed, standalone synthetic fixture")
    with tempfile.TemporaryDirectory(prefix="sda-quack-") as folder:
        db = Path(folder) / "pilot.duckdb"
        shutil.copyfile(source, db)
        shutil.copyfile(db, db.with_name("baseline.duckdb"))
        with duckdb.connect(str(db), config={"threads": 2}) as owner:
            if owner.execute("SELECT talent_code FROM catalog.talents").fetchall() != [
                ("DEMO_JOHNNY",)
            ]:
                raise ValueError("Expected only the synthetic demo talent")
            owner.execute("LOAD '" + str(extension).replace("'", "''") + "'")
            token = secrets.token_hex(24)
            uri = f"quack:127.0.0.1:{port}"
            owner.execute(f"CALL quack_serve('{uri}', token='{token}')").fetchall()
            try:
                yield owner, dict(QPORT=str(port), QTOKEN=token, QEXT=str(extension)), db
            finally:
                owner.execute(f"CALL quack_stop('{uri}')").fetchall()

@contextmanager
def pilot_reader(settings):
    """Use a separate Python client connection with a server-side read transaction."""
    import duckdb

    port = int(settings["QPORT"])
    token = settings["QTOKEN"]
    if len(token) != 48 or not all(c in "0123456789abcdef" for c in token):
        raise ValueError("Invalid pilot token")
    with duckdb.connect(":memory:") as client:
        client.execute("LOAD '" + settings["QEXT"].replace("'", "''") + "'")
        try:
            client.execute(f"ATTACH 'quack:127.0.0.1:{port}' AS remote (TOKEN '{token}')")
        except duckdb.Error:
            raise RuntimeError("Could not attach the pilot database") from None
        client.execute("CONNECT remote")
        client.execute("BEGIN TRANSACTION READ ONLY")
        yield client
