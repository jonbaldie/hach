"""Recognize the release patch delta in two immutable Git trees."""
from __future__ import annotations
import re
import subprocess
from typing import TypedDict


class VersionDelta(TypedDict):
    old_version: str
    new_version: str


class Evidence(VersionDelta):
    base_tree: str
    full_run: str | None


VERSION = re.compile(rb'(?im)^version[ \t]*:[ \t]*(?P<version>(?:[0-9]+\.){2}'
                     rb'(?P<patch>0|[1-9][0-9]*)(?:\.[0-9]+)?)[ \t]*\r?$')


def git(*args: str) -> bytes:
    return subprocess.check_output(['git', *args], stderr=subprocess.PIPE)


def version_delta(base: str, head: str) -> VersionDelta | None:
    """Return the patch bump only when every other root entry and byte matches."""
    trees = []
    blobs = []
    try:
        for ref in (base, head):
            entries = git('ls-tree', '-z', ref).split(b'\0')
            cabal = [row for row in entries if row.partition(b'\t')[2] == b'hach.cabal']
            if len(cabal) != 1:
                return None
            entries.remove(cabal[0])
            mode, kind, oid = cabal[0].split(b'\t', 1)[0].split()
            if kind != b'blob' or mode not in (b'100644', b'100755'):
                return None
            trees.append((mode, entries))
            blobs.append(git('cat-file', 'blob', oid.decode()))
    except subprocess.CalledProcessError:
        return None
    if trees[0] != trees[1]:
        return None

    tokens = []
    surrounding = []
    for blob in blobs:
        # Count all version declarations so a malformed second one cannot hide.
        if len(re.findall(rb'(?im)^[ \t]*version[ \t]*:', blob)) != 1:
            return None
        field = VERSION.search(blob)
        if field is None:
            return None
        tokens.append(field)
        surrounding.append((blob[:field.start('patch')], blob[field.end('patch'):]))
    if surrounding[0] != surrounding[1]:
        return None
    old, new = tokens
    old_patch, new_patch = old['patch'], new['patch']
    if (len(new_patch), new_patch) <= (len(old_patch), old_patch):
        return None
    return VersionDelta(old_version=old['version'].decode(), new_version=new['version'].decode())
