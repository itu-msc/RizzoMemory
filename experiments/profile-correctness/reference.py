"""Validate the pinned source archives used by both correctness runners."""
import hashlib
import json
from pathlib import Path

ORIGINAL_MANIFEST = Path(__file__).resolve().parent.parent / "research-candidate/build-reference.json"
PIN_COMMITS = {
    "c299016": "c29901622b79af3fc0fc033aefde8a5b49fd8168",
    "966f97f": "966f97f9eb490d6582877c2b299e084f88e9c874",
}
COMPONENTS = ("bin", "lib", "runtime", "stdlib")


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def component(path):
    return next((name for name in COMPONENTS if path.startswith(f"src/{name}/")), None)


def source_hashes(ref):
    if "sources" in ref:
        # The rebuild recipe records all of src. Only these four directories
        # supply compiler, runtime and standard library sources for replay.
        return {path: digest for path, digest in ref["sources"].items() if component(path)}
    files = {}
    for key in ("compiler_source_digest", "runtime_digest", "stdlib_digest"):
        for record in ref[key]["files"]:
            path = record["path"]
            if path in files:
                raise ValueError(f"duplicate source record: {path}")
            files[path] = record["sha256"]
    return files


def validate_reference(archives, manifest, pin):
    """Require the current binary hash and the complete original pinned source set."""
    archive = archives / pin
    ref = manifest["references"][pin]
    original = json.loads(ORIGINAL_MANIFEST.read_text())["references"][pin]
    commit = PIN_COMMITS[pin]
    if ref["commit"] != commit or original["commit"] != commit:
        raise ValueError(f"{pin}: commit differs from pinned commit")
    compiler = archive / "_build/default/src/bin/main.exe"
    compiler_hash = sha(compiler)
    if compiler_hash != ref["compiler_sha256"]:
        raise ValueError(f"{pin}: compiler hash differs from archive manifest")

    expected = source_hashes(original)
    declared = source_hashes(ref)
    actual = {str(path.relative_to(archive)): sha(path)
              for name in COMPONENTS for path in (archive / "src" / name).rglob("*")
              if path.is_file()}
    for label, files in (("manifest", declared), ("archive", actual)):
        if set(files) != set(expected):
            missing = sorted(set(expected) - set(files))
            extra = sorted(set(files) - set(expected))
            raise ValueError(f"{pin}: incomplete or extra {label} sources: missing={missing}, extra={extra}")
        for path, digest in expected.items():
            if files[path] != digest:
                raise ValueError(f"{pin}: {label} source differs from pinned source: {path}")

    return {"commit": commit, "compiler": str(compiler), "compiler_sha256": compiler_hash,
            **{name: {path: digest for path, digest in actual.items() if component(path) == name}
               for name in ("runtime", "stdlib")},
            "compiler_source": {path: digest for path, digest in actual.items()
                                if component(path) in ("bin", "lib")}}
