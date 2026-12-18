"""SHA-256 of the notes.csv a derived table was built from.

A fresh clone sets file modification times, and notes.csv is downloaded
afterwards, so those times cannot say whether a derived table matches the
notes. The builders write <output>.notes_sha256. Later steps compare that
hash with the current notes.csv.
"""
from __future__ import annotations

import hashlib
from pathlib import Path


def file_sha256(path):
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def sidecar_path(csv_path):
    return str(csv_path) + ".notes_sha256"


def write_notes_sha(csv_path, notes_path):
    digest = file_sha256(notes_path)
    Path(sidecar_path(csv_path)).write_text(
        f"notes_sha256: {digest}\n", encoding="utf-8"
    )
    return digest


def read_notes_sha(csv_path):
    path = Path(sidecar_path(csv_path))
    if not path.exists():
        return None
    line = path.read_text(encoding="utf-8").splitlines()
    if not line:
        return None
    text = line[0].strip()
    prefix = "notes_sha256:"
    if text.startswith(prefix):
        return text[len(prefix):].strip()
    return text or None
