"""One loopback Quack owner for an isolated copy of the synthetic dashboard."""

from contextlib import contextmanager
import secrets
import shutil
import tempfile
from pathlib import Path

from py_scripts.lib.quack_access import install_access
from py_scripts.lib.utils.paths import processed_root


@contextmanager
def demo_files():
    """Keep both disposable copies until recovery checks finish."""
    source = processed_root() / "Dashboard_demo" / "JohnnySuncakes_demo.duckdb"
    if source.is_symlink() or Path(f"{source}.wal").exists():
        raise ValueError("Use the closed, standalone synthetic fixture")
    with tempfile.TemporaryDirectory(prefix="sda-quack-") as folder:
        db = Path(folder) / "pilot.duckdb"
        shutil.copyfile(source, db)
        shutil.copyfile(db, db.with_name("baseline.duckdb"))
        yield db


@contextmanager
def demo_service(extension: Path, port: int, db: Path):
    import duckdb

    if duckdb.__version__ != "2.0.1" or not 1024 <= port <= 65535:
        raise ValueError("Expected DuckDB 2.0.1 and an unprivileged port")
    if db.name != "pilot.duckdb" or db.is_symlink() or not db.is_file():
        raise ValueError("Expected the disposable pilot copy")
    extension = extension.resolve(strict=True)
    with duckdb.connect(str(db), config={"threads": 2}) as owner:
        if owner.execute("SELECT talent_code FROM catalog.talents").fetchall() != [
            ("DEMO_JOHNNY",)
        ]:
            raise ValueError("Expected only the synthetic demo talent")
        owner.execute("LOAD '" + str(extension).replace("'", "''") + "'")
        credentials = install_access(owner)
        token = secrets.token_hex(24)
        uri = f"quack:127.0.0.1:{port}"
        owner.execute(f"CALL quack_serve('{uri}', token='{token}')").fetchall()
        try:
            owner.execute("SET GLOBAL enable_external_access = false")
            owner.execute("SET GLOBAL lock_configuration = true")
            yield owner, dict(QPORT=str(port), QEXT=str(extension), **credentials), db
        finally:
            owner.execute(f"CALL quack_stop('{uri}')").fetchall()
