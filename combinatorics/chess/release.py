"""Build and inspect the private, chess-only submission supplement.

This module has no publishing operation. Inputs are an explicit allowlist;
repository history, unrelated projects, and optional formal proofs are omitted.
"""

from gzip import GzipFile
from hashlib import sha256
from io import BytesIO
from pathlib import Path, PurePosixPath
from tempfile import NamedTemporaryFile, TemporaryDirectory
import json
import os
import shlex
import subprocess
import sys
import tarfile
import zlib


ROOT = Path(__file__).resolve().parents[2]
CHESS = "combinatorics/chess"
SOURCE_NAMES = (
    "CountChessDirect.hs", "CountChessJoint.hs", "CountChessJointTest.hs",
    "CountChessPawnExclusions.hs", "CountChessPawnExclusionsTest.hs",
    "CountChessGourionLanguage.hs", "CountChessGourionLanguageTest.hs",
    "count_chess.py", "verify_constraint_systems.py", "release.py", "test_release.py",
    "Makefile", "SOURCES.sha256", "REPRODUCTION.md",
)
DATA_NAMES = (
    "gourion_symbolic16_14.txt", "gourion_all16_safe_bounds.txt",
    "mcdonagh_exclusion_bounds.txt", "joint_constraint_counts.json",
    "gourion_square_colors16_14.txt", "joint_square_color_counts.json",
)
TABLE_NAMES = tuple(f"{branch}-{mode}.txt"
                    for branch in ("ordinary", "target-0", "target-1", "target-2", "target-3")
                    for mode in ("Unrestricted", "WhiteFailure", "BlackFailure", "BothFailures"))
INPUTS = {
    "README.md": f"{CHESS}/REPRODUCTION.md",
    f"{CHESS}/COPYING": f"{CHESS}/COPYING",
    f"{CHESS}/LICENSING.md": f"{CHESS}/LICENSING.md",
    **{f"{CHESS}/{name}": f"{CHESS}/{name}" for name in SOURCE_NAMES},
    **{f"{CHESS}/publication/{name}": f"{CHESS}/publication/{name}" for name in DATA_NAMES},
    **{f"{CHESS}/publication/mcdonagh_exclusion_tables/{name}":
       f"{CHESS}/publication/mcdonagh_exclusion_tables/{name}" for name in TABLE_NAMES},
    "combinatorics/__init__.py": "combinatorics/__init__.py",
    f"{CHESS}/__init__.py": f"{CHESS}/__init__.py",
    "combinatorics/licenses/ChessPositionRanking-MIT.txt": "combinatorics/licenses/ChessPositionRanking-MIT.txt",
}
MANIFEST = "MANIFEST.json"
MAX_COMPRESSED_BYTES = 16 * 1024**2
MAX_DECOMPRESSED_BYTES = 64 * 1024**2
MAX_MEMBER_BYTES = 16 * 1024**2


def digest(data):
    return sha256(data).hexdigest()


def read_inputs(root):
    root = Path(root).resolve()
    contents = {}
    for name, source in INPUTS.items():
        path = root / source
        if not path.is_file() or path.is_symlink() or not path.resolve().is_relative_to(root):
            raise ValueError(f"Missing or unsafe release input: {source}")
        contents[name] = path.read_bytes()
    return contents


def build(destination, *, root=ROOT):
    """Write a deterministic review archive without Git metadata or publication."""
    contents = read_inputs(root)
    pins = {}
    for line in contents[f"{CHESS}/SOURCES.sha256"].decode().splitlines():
        pin, name = line.split()
        if name in pins or name not in SOURCE_NAMES:
            raise ValueError("Invalid source manifest entry")
        pins[name] = pin
    expected = {name: digest(contents[f"{CHESS}/{name}"])
                for name in SOURCE_NAMES if name != "SOURCES.sha256"}
    if pins != expected:
        raise ValueError("Source manifest is stale or incomplete")
    manifest = {
        "schema": 1,
        "status": "private_review_snapshot",
        "public_release_authorized": False,
        "original_code_license": "GPL-3.0-only",
        "formal_proofs_included": False,
        "files": {name: digest(data) for name, data in sorted(contents.items())},
    }
    contents[MANIFEST] = (json.dumps(manifest, indent=2, sort_keys=True) + "\n").encode()
    output = BytesIO()
    with GzipFile(fileobj=output, mode="wb", filename="", mtime=0) as compressed:
        with tarfile.open(fileobj=compressed, mode="w", format=tarfile.USTAR_FORMAT) as archive:
            for name, data in sorted(contents.items()):
                entry = tarfile.TarInfo(name)
                entry.size = len(data)
                entry.mode = 0o644
                entry.mtime = 0
                archive.addfile(entry, BytesIO(data))
    if read_inputs(root) != {name: data for name, data in contents.items() if name != MANIFEST}:
        raise RuntimeError("Release inputs changed during packaging")
    destination = Path(destination)
    destination.parent.mkdir(parents=True, exist_ok=True)
    with NamedTemporaryFile(dir=destination.parent, prefix=destination.name + ".",
                            suffix=".tmp", delete=False) as stream:
        temporary = Path(stream.name)
        try:
            stream.write(output.getvalue())
            stream.close()
            inspect(temporary)
            temporary.replace(destination)
        finally:
            temporary.unlink(missing_ok=True)
    return {"archive_sha256": digest(output.getvalue()), "file_count": len(contents),
            "status": manifest["status"]}


def inspect(path):
    """Validate the complete archive before permitting extraction."""
    return inspect_bytes(read_archive(path))


def read_archive(path):
    with Path(path).open("rb") as stream:
        compressed = stream.read(MAX_COMPRESSED_BYTES + 1)
    if len(compressed) > MAX_COMPRESSED_BYTES:
        raise ValueError("Archive exceeds compressed size limit")
    return compressed


def inspect_bytes(compressed):
    """Inspect one bounded byte snapshot, also used to identify verification."""
    if len(compressed) > MAX_COMPRESSED_BYTES:
        raise ValueError("Archive exceeds compressed size limit")
    # tarfile stops at the tar terminator without validating the gzip trailer
    # or bytes beyond it. Check the whole single-member gzip stream first.
    decoder = zlib.decompressobj(wbits=31)
    try:
        payload = decoder.decompress(compressed, MAX_DECOMPRESSED_BYTES + 1)
    except zlib.error as error:
        raise ValueError("Invalid gzip stream") from error
    if len(payload) > MAX_DECOMPRESSED_BYTES or decoder.unconsumed_tail:
        raise ValueError("Archive exceeds decompressed size limit")
    if not decoder.eof or decoder.unused_data:
        raise ValueError("Incomplete gzip stream or trailing archive bytes")
    with tarfile.open(fileobj=BytesIO(payload), mode="r:") as archive:
        expected = set(INPUTS) | {MANIFEST}
        data = {}
        end = 0
        for entry in archive:
            if len(data) >= len(expected) or entry.name not in expected or entry.name in data:
                raise ValueError("Unexpected or duplicate archive member")
            name = PurePosixPath(entry.name)
            if not entry.isfile() or name.is_absolute() or ".." in name.parts:
                raise ValueError("Unsafe archive member")
            if entry.size < 0 or entry.size > MAX_MEMBER_BYTES:
                raise ValueError("Unexpectedly large release member")
            if entry.offset != end or entry.offset_data != end + tarfile.BLOCKSIZE:
                raise ValueError("Unexpected archive extension records")
            end = entry.offset_data + ((entry.size + tarfile.BLOCKSIZE - 1)
                                      // tarfile.BLOCKSIZE) * tarfile.BLOCKSIZE
            data[entry.name] = archive.extractfile(entry).read()
        if set(data) != expected:
            raise ValueError("Missing archive members")
        padding = payload[end:]
        if len(padding) < 2 * tarfile.BLOCKSIZE or len(payload) % tarfile.BLOCKSIZE or any(padding):
            raise ValueError("Invalid tar terminator or trailing archive payload")
    manifest = json.loads(data.pop(MANIFEST))
    if manifest.get("schema") != 1 or manifest.get("status") != "private_review_snapshot" \
            or manifest.get("public_release_authorized") is not False \
            or manifest.get("formal_proofs_included") is not False \
            or manifest.get("original_code_license") != "GPL-3.0-only":
        raise ValueError("Unexpected release status")
    if manifest["files"] != {name: digest(value) for name, value in data.items()}:
        raise ValueError("Archive content does not match the manifest")
    return manifest, data


def verify(path, *, full=False, full_square_colors=False):
    """Verify both counts in an isolated extraction.

    By default both counts use the supplied tables. Set full to regenerate
    the origin and scalar capture tables, and full_square_colors to regenerate
    the bishop square-color histogram. These options can be used together.

    Launch this outer driver through the host's bounded-job mechanism. It does
    not start a nested resource scope or access the network.
    """
    compressed = read_archive(path)
    manifest, contents = inspect_bytes(compressed)
    # A caller's dry-run, touch, ignore-error, jobserver, or injected makefile
    # settings must not turn verification into a successful no-op.
    make_environment = {key: value for key, value in os.environ.items()
                        if key not in {"MAKEFLAGS", "GNUMAKEFLAGS", "MFLAGS",
                                       "MAKEOVERRIDES", "MAKEFILES", "MAKELEVEL"}}
    # Override inherited PYTHON with the interpreter already running this audit.
    make = ["make", f"PYTHON={shlex.quote(sys.executable)}"]
    with TemporaryDirectory(prefix="chess-submission-") as temporary:
        root = Path(temporary)
        for name, data in contents.items():
            target = root / name
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(data)
        cwd = root / CHESS

        def regenerate_table(filename, target, *make_variables):
            table = cwd / "publication" / filename
            table.unlink()
            subprocess.run([*make, *make_variables, target], cwd=cwd, env=make_environment, check=True)
            if not table.is_file() or table.read_bytes() != contents[f"{CHESS}/publication/{filename}"]:
                raise RuntimeError(f"Regeneration did not reproduce {filename}")

        if full:
            # Keep published inputs intact and compare coefficient values,
            # since regenerated records have different elapsed-time metadata.
            table_dir = cwd / "publication/mcdonagh_exclusion_tables"
            table_dir.rename(table_dir.with_name("reference_origin_tables"))
            regenerate_table("gourion_symbolic16_14.txt", "regenerate-capture")
            subprocess.run([*make, "check-regenerated"], cwd=cwd, env=make_environment, check=True)
        if full_square_colors:
            # Older archive targets default to a 768-MiB heap. GHC 9.4 also
            # reserves only part of RLIMIT_AS for heap addresses on Linux.
            regenerate_table("gourion_square_colors16_14.txt", "regenerate-square-colors",
                             "HALL_LIMIT=timeout 14400s prlimit --as=12884901888 --",
                             "RTS=+RTS -M4g -RTS")
        subprocess.run([*make, "check"], cwd=cwd, env=make_environment, check=True)
        for name, expected in manifest["files"].items():
            if full and "/mcdonagh_exclusion_tables/" in name:
                continue
            if digest((root / name).read_bytes()) != expected:
                raise RuntimeError(f"Packaged input changed during verification: {name}")
    return {"status": "passed", "full_regeneration": full, "square_color_regeneration": full_square_colors,
            "archive_sha256": digest(compressed)}
