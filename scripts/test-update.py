#!/usr/bin/env python3
"""Exercise the public updater against an isolated HTTPS release server."""
from contextlib import contextmanager
import hashlib
import http.server
import io
import json
import os
from pathlib import Path
import platform
import shutil
import ssl
import subprocess
import sys
import tarfile
import tempfile
import threading


LATEST = '/repos/jonbaldie/hach/releases/latest'


class QuietHandler(http.server.BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass


class ReleaseHandler(QuietHandler):
    def do_GET(self):
        self.server.requests.append((self.path, self.headers.get_all('User-Agent')))
        status, headers, body = self.server.responses.get(self.path, (404, {}, b''))
        self.send_response(status)
        for key, value in headers.items():
            self.send_header(key, value)
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)


class ProxyHandler(QuietHandler):
    def do_CONNECT(self):
        self.connection.settimeout(10)
        self.send_response(200)
        self.end_headers()
        with self.server.tls.wrap_socket(self.connection, server_side=True) as tunnel:
            ReleaseHandler(tunnel, self.client_address, self.server)


@contextmanager
def release_server(root):
    cert = root / 'cert.pem'
    key = root / 'key.pem'
    config = root / 'openssl.cnf'
    config.write_text(
        '[req]\nprompt=no\ndistinguished_name=dn\nx509_extensions=extensions\n'
        '[dn]\nCN=Hach updater test\n[extensions]\nbasicConstraints=critical,CA:TRUE\n'
        'subjectAltName=DNS:api.github.com,DNS:github.com,DNS:release-assets.githubusercontent.com\n'
    )
    subprocess.run(
        ['openssl', 'req', '-x509', '-newkey', 'rsa:2048', '-nodes', '-days', '1',
         '-config', str(config), '-out', str(cert), '-keyout', str(key)],
        check=True, capture_output=True, timeout=30,
    )
    with http.server.ThreadingHTTPServer(('127.0.0.1', 0), ProxyHandler) as server:
        server.tls = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        server.tls.load_cert_chain(cert, key)
        server.requests = []
        server.responses = {}
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        proxy = f'http://127.0.0.1:{server.server_port}'
        home = root / 'home'
        home.mkdir()
        env = {key: os.environ[key] for key in ('PATH', 'LANG', 'LC_ALL', 'TMPDIR') if key in os.environ}
        env.update(HOME=str(home), XDG_CONFIG_HOME=str(home / '.config'), SSL_CERT_FILE=str(cert),
                   https_proxy=proxy, NO_PROXY='', GHCRTS='-N2')
        try:
            yield server, env
        finally:
            server.shutdown()
            thread.join()


def metadata(version, *, prerelease=False):
    return 200, {}, json.dumps(dict(tag_name=f'v{version}', draft=False, prerelease=prerelease)).encode()


def binary_archive(version):
    binary = f'#!/bin/sh\nprintf "hach {version}.0\\n"\n'.encode()
    output = io.BytesIO()
    with tarfile.open(fileobj=output, mode='w:gz') as tar:
        member = tarfile.TarInfo('hach')
        member.size = len(binary)
        tar.addfile(member, io.BytesIO(binary))
    return output.getvalue(), binary


def verify(binary, root, server, env):
    install = root / 'installed'
    search = root / 'bin'
    install.mkdir()
    search.mkdir()
    target = install / 'hach'
    launcher = search / 'hach'
    shutil.copyfile(binary, target)
    target.chmod(0o751)
    launcher.symlink_to(Path('../installed/hach'))
    decoy = root / 'hach'
    decoy.write_text('Separate Hach installation\n')
    decoy.chmod(0o755)
    env = dict(env, PATH=f'{root}{os.pathsep}{env["PATH"]}')
    before = hashlib.sha256(target.read_bytes()).digest()
    original_inode = target.stat().st_ino

    def run(status, *expected):
        server.requests.clear()
        result = subprocess.run([launcher, 'update'], env=env, text=True, capture_output=True, timeout=25)
        assert result.returncode == status, result
        assert server.requests == [(path, [f'hach/{current}']) for path in expected], server.requests
        assert launcher.readlink() == Path('../installed/hach')
        assert decoy.read_text() == 'Separate Hach installation\n'
        assert target.stat().st_mode & 0o777 == 0o751
        assert not list(install.glob('.hach-update-*'))
        return result

    _, current = subprocess.check_output([launcher, '--version'], text=True, env=env).split()
    current_parts = current.split('.')
    same_version = '.'.join(current_parts[:3]) if current_parts[3:] == ['0'] else current
    server.responses[LATEST] = metadata(same_version)
    assert run(0, LATEST).stdout == f'Hach {current} is up to date.\n'
    assert hashlib.sha256(target.read_bytes()).digest() == before

    major, minor, patch = map(int, current_parts[:3])
    latest = f'{major}.{minor}.{patch + 1}'
    server.responses[LATEST] = metadata(latest, prerelease=True)
    assert 'stable' in run(1, LATEST).stderr
    assert hashlib.sha256(target.read_bytes()).digest() == before

    system = 'darwin' if sys.platform == 'darwin' else 'linux'
    architecture = 'arm64' if platform.machine() in ('aarch64', 'arm64') else 'amd64'
    name = f'hach_{latest}_{system}_{architecture}.tar.gz'
    prefix = f'/jonbaldie/hach/releases/download/v{latest}/'
    checksums, archive, redirected = prefix + 'checksums.txt', prefix + name, '/fixture/archive'
    tar, expected_binary = binary_archive(latest)
    server.responses.update({
        LATEST: metadata(latest),
        checksums: (200, {}, f'{"0" * 64}  {name}\n'.encode()),
        archive: (302, {'Location': 'https://release-assets.githubusercontent.com' + redirected}, b''),
        redirected: (200, {}, tar),
    })

    assert 'checksum' in run(1, LATEST, checksums, archive, redirected).stderr
    assert hashlib.sha256(target.read_bytes()).digest() == before

    server.responses[checksums] = (200, {}, f'{hashlib.sha256(tar).hexdigest()}  {name}\n'.encode())
    assert latest in run(0, LATEST, checksums, archive, redirected).stdout
    assert target.read_bytes() == expected_binary
    assert target.stat().st_ino != original_inode
    version = subprocess.check_output([launcher, '--version'], text=True, env=env)
    assert version.strip() == f'hach {latest}.0', version


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-update-') as name:
        root = Path(name)
        with release_server(root) as (server, env):
            verify(Path(sys.argv[1]).resolve(), root, server, env)
    print('PASS: hach update accepts stable releases, rejects bad checksums, and replaces the invoked binary atomically.')
