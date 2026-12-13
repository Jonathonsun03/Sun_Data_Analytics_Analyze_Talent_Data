"""Default-deny access for the isolated DuckDB 2.0.1 JohnnySuncakes trial."""

from collections import OrderedDict
from hashlib import sha256
import re
import secrets
from threading import Lock

# Pin the complete reviewed statements sent by the signed extension and R
# dashboard. Never learn permissions from incoming requests. Only ISO date
# digits may vary. Unrecognized versions, projections and scopes fail closed.
_DASHBOARD = frozenset({
    "54ddb0b0e1a5f135cafa5cf240737974734e1740e849fc4dcb0b4695e4a054cc",  # Quack schema discovery
    "ad7fe43447fcad0bf84f3848f9d493791cd689d61d3774f73ccbc8bf21669848",  # Quack table discovery
    "ae77cf00ff3ed61e905f1ad3b75252f3df20d75c80fcdcacb15a195dd6867797",  # catalog bounds
    "2d4a85318462daa6fc8d6d530677536be95c457acec56404c7fa366de51ce2aa",  # talent list
    "9936ada0633cb2e161f5fe68705be9c531174873b253a3080ed82f48326bdb70",  # latest analytics
    "3da1b32f91bfd8de5277abebaadc91f33e0379c1ed657c53b28eba6a0d495772",  # latest monetary
    "ac71e84f904e51bddf88b7ebb185861d88ed7f151b4e449961862135378b4aa8",  # classification
    "7b6de6ccf030da8f4ede51fcc80aa04d1a969e71ef217c858f4424affcb2d748",  # label mappings
    "06c5ff93dbeed57a1beff973a22076bdac0be8d7ad975c1dca3c9cf10057db7b",  # lifecycle mart check
    "8eb5ce4d06e5108e2119304beb3d565bd931136a541ff570b789909306051736",  # lifecycle analytics
    "ff26fc1c4c95e77c800e318f6ff19bcd736e74b0be5aab11bfec127f7804cae3",  # lifecycle monetary
    "f6e185db00cc5be69b1637172b2dc19291060b41dcf3370938669c288b4a4550",  # geography mart check
    "75eeb19d7d8f2f63a39187ffc3cdc98a47f292eabf75c015235f89fc1a4f7f59",  # demographics
    "2d51eacbeeb5bcfb14e3827ba9bfeaaf51560fb4973d4eb9452fb7f0bb7767f0",  # geography
    "96574572335a657e151a46b7f695bf729a4cbe2910ff27d1f30614157c8ad4d1",  # analytics history
})
_READS = frozenset({
    "BEGIN TRANSACTION READ ONLY", "BEGIN TRANSACTION", "COMMIT", "ROLLBACK",
    'DESCRIBE SELECT * FROM "text".subtitle_sentence_units WHERE FALSE',
    "SELECT count(*) FROM catalog.videos",
    "SELECT i FROM main.pilot_tx ORDER BY i",
    "SELECT count(*) FROM text.subtitle_sentence_units",
    "SELECT count(*) n FROM text.subtitle_sentence_units",
    "SELECT sentence_text FROM text.subtitle_sentence_units ORDER BY sentence_number",
    "SELECT * FROM text.subtitle_sentence_units WHERE video_id = 'video-1' "
    "AND source_scope = 'notebook_sample' ORDER BY sentence_number",
})


def reader_permitted(sql):
    if sql in _READS:
        return True
    normalized = re.sub(r"'[0-9]{4}-[0-9]{2}-[0-9]{2}'", "'DATE'", sql)
    return sha256(normalized.encode()).hexdigest() in _DASHBOARD


def install_access(owner):
    """Bind the role to the server-issued session, independent of transactions."""
    reader, writer = secrets.token_hex(24), secrets.token_hex(24)
    sessions = OrderedDict()
    lock = Lock()

    def authenticate(session, supplied, server_token):
        supplied = supplied.encode()
        can_write = secrets.compare_digest(supplied, writer.encode())
        can_read = secrets.compare_digest(supplied, reader.encode())
        if not (can_read or can_write):
            return False
        with lock:
            if session in sessions:
                return False
            # No disconnect hook. Eviction denies further queries on old sessions.
            if len(sessions) >= 1024:
                sessions.popitem(last=False)
            sessions[session] = can_write
        return True

    def authorize(session, sql):
        with lock:
            role = sessions.get(session)
        return role is True or (role is False and reader_permitted(sql))

    for name, callback, arity in (
        ("authentication", authenticate, 3), ("authorization", authorize, 2)
    ):
        function = f"pilot_{name}"
        owner.create_function(function, callback, ["VARCHAR"] * arity, "BOOLEAN", side_effects=True)
        owner.execute(f"SET GLOBAL quack_{name}_function = '{function}'")
    return {"QREADER": reader, "QWRITER": writer}
