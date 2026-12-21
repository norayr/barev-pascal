#!/usr/bin/env python3
"""Exchange pinned chat messages with the C and VOC Barev test hosts."""
import argparse
import base64
import hashlib
import os
from pathlib import Path
import signal
import socket
import struct
import subprocess
import tempfile
import zlib

from cryptography.hazmat.primitives import serialization
from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PrivateKey

parser = argparse.ArgumentParser()
parser.add_argument("streamtest", type=Path)
parser.add_argument("--purple", type=Path, help="directory with libbarev.so and tests/auth-protocol-host")
parser.add_argument("--voc", type=Path, help="directory with ProtocolHost and libvoc-barev-test.so")
args = parser.parse_args()
if not args.purple and not args.voc:
    parser.error("select --purple or --voc")


def public(seed):
    return Ed25519PrivateKey.from_private_bytes(seed).public_key().public_bytes(
        serialization.Encoding.Raw, serialization.PublicFormat.Raw)


alice, bob = bytes(range(32)), bytes(range(1, 33))


def prepare(root):
    directory = root / "barev"
    directory.mkdir(mode=0o700)
    for subdir in ["identities", "accounts"]:
        (directory / subdir).mkdir(mode=0o700)
    own = public(alice)
    key = directory / "identities" / (own.hex() + ".key")
    key.write_bytes(b"BAREVID1" + alice + own)
    key.chmod(0o600)
    digest = hashlib.sha256(b"Barev account v1\nalice").hexdigest()
    link = directory / "accounts" / (digest + ".identity")
    link.write_bytes(b"BAREVAC1" + own)
    link.chmod(0o600)
    digest = hashlib.sha256(b"Barev peer pin v1\n" + own + b"bob@200::2").digest()
    pin = directory / ("peer-" + digest.hex() + ".pin")
    pin.write_bytes(b"BAREVPN1" + own + digest + public(bob))
    pin.chmod(0o600)


def timeout(signum, frame):
    raise TimeoutError("plugin response deadline")


signal.signal(signal.SIGALRM, timeout)


def picture(padding):
    def chunk(name, data):
        return struct.pack(">I", len(data)) + name + data + struct.pack(">I", zlib.crc32(name + data))
    return (b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", 2, 1, 8, 2, 0, 0, 0))
            + chunk(b"tEXt", b"test\0" + b"x" * padding)
            + chunk(b"IDAT", zlib.compress(b"\0abcdef")) + chunk(b"IEND", b""))


def wait_line(host, prefix):
    signal.alarm(20)
    try:
        for line in host.stdout:
            if line.startswith(prefix):
                return line.strip()
        raise RuntimeError(f"plugin closed before {prefix}")
    finally:
        signal.alarm(0)


def exchange(root, voc, server):
    prepare(root)
    env = dict(os.environ, HOME=str(root), XDG_CONFIG_HOME=str(root), XDG_CACHE_HOME=str(root),
               XDG_DATA_HOME=str(root), DBUS_SESSION_BUS_ADDRESS=f"unix:path={root}/no-bus",
               BAREV_TEST_IMAGE_BOB="64", BAREV_TEST_IMAGE_NAME="image-input.png")
    with socket.socket(socket.AF_INET6, socket.SOCK_STREAM) as listener:
        listener.bind(("::1", 0))
        listener.listen(1)
        listener.settimeout(10)
        if voc:
            argv = [args.voc / "ProtocolHost", args.voc / "libvoc-barev-test.so", root,
                    str(listener.getsockname()[1] if server else 9), "gio"]
            fds = ()
        else:
            local, peer = socket.socketpair()
            argv = [args.purple / "tests/auth-protocol-host", root, args.purple / "libbarev.so",
                    str(local.fileno()), "client" if server else "server"]
            fds = (local.fileno(),)
        host = subprocess.Popen(argv, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                text=True, env=env, pass_fds=fds)
        try:
            if not voc:
                local.close()
            port = int(wait_line(host, "READY ").split()[1])
            if voc:
                peer = listener.accept()[0] if server else socket.create_connection(("::1", port), timeout=10)
            with peer:
                proc = subprocess.Popen([args.streamtest.resolve(), bob.hex(), public(alice).hex(),
                                         str(peer.fileno()), "server" if server else "client"] +
                                        ([str(root)] if voc else []),
                                        pass_fds=(peer.fileno(),))
            try:
                message = wait_line(host, "MESSAGE ")
                assert base64.b64decode(message.split()[1]) == b"hello from Pascal", message
                if not voc:
                    reply = wait_line(host, "MESSAGE ")
                    assert base64.b64decode(reply.split()[1]) == (
                        b"> hello from Pascal\n\nreply from Pascal"), reply
                print("security", file=host.stdin, flush=True)
                state = wait_line(host, "SECURITY ")
                assert state == "SECURITY 3 SHA256:" + hashlib.sha256(public(bob)).hexdigest(), state
                for padding in (0, 100000):
                    image = picture(padding)
                    (root / "image-input.png").write_bytes(image)
                    print("image-send-conversation", file=host.stdin, flush=True)
                    wait_line(host, "IMAGE-SENT ")
                    preview = base64.b64decode(wait_line(host, "IMAGE ").split()[1])
                    assert preview[:24] == image[:24]
                if voc:
                    print("file-generate 131077", file=host.stdin, flush=True)
                    wait_line(host, "FILE-OFFERED")
                    line = wait_line(host, "MESSAGE ")
                    assert base64.b64decode(line.split()[1]) == b"direct file received", line
                    assert (root / "outgoing.bin").read_bytes() == (root / "received.bin").read_bytes()
                print("send " + base64.b64encode(b"hello from plugin").decode(), file=host.stdin, flush=True)
                assert proc.wait(timeout=20) == 0
            finally:
                if proc.poll() is None:
                    proc.kill()
                proc.wait()
            print("quit", file=host.stdin, flush=True)
            assert host.wait(timeout=10) == 0
        finally:
            if host.poll() is None:
                host.kill()
            host.wait()


for native, folder in [(False, args.purple), (True, args.voc)]:
    if folder:
        for incoming in (False, True):
            with tempfile.TemporaryDirectory() as profile:
                exchange(Path(profile), native, incoming)
        print(f"{folder}: pinned chat, BoB, IBB and direct files passed in both directions", flush=True)
