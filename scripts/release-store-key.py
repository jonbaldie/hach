"""Key the release store on exact build inputs except the local version token."""
import hashlib
import os
from pathlib import Path
import re


def store_key():
    digest = hashlib.sha256()
    projects = sorted(Path('.').glob('cabal.project*'))
    if not {Path('cabal.project'), Path('cabal.project.freeze')} <= set(projects):
        raise ValueError('missing project or freeze file')
    for path in [Path('hach.cabal'), *projects]:
        data = path.read_bytes()
        if path.name == 'hach.cabal':
            fields = re.findall(rb'(?im)^version[ \t]*:', data)
            data, count = re.subn(rb'(?im)^(version[ \t]*:[ \t]*)[0-9]+(?:\.[0-9]+){2,3}(?=[ \t]*\r?$)',
                                  rb'\g<1>VERSION', data)
            if count != 1 or len(fields) != 1:
                raise ValueError('expected one numeric package version')
        digest.update(path.name.encode() + b'\0' + hashlib.sha256(data).digest())
    digest.update(os.environ['RELEASE_OPT'].encode())
    return 'release-store-v1-{}-{}-{}-{}'.format(
        os.environ['PLATFORM'], os.environ['GHC_VERSION'], os.environ['CABAL_VERSION'], digest.hexdigest())


if __name__ == '__main__':
    print(store_key())
