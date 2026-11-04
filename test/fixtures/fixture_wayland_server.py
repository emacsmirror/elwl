#!/usr/bin/env python3
"""Fixture Wayland server for elwl W1 tests.

Usage: fixture_wayland_server.py SOCKET_PATH RESULT_PATH [normal|close]

Normal mode:
  - wl_display.get_registry -> announces wl_compositor, wl_shm, wl_test
  - wl_display.sync         -> wl_callback.done + wl_display.delete_id
  - wl_registry.bind        -> appended to RESULT_PATH as JSON
  - wl_test.explode         -> wl_display.error
  - wl_test.remove_global   -> wl_registry.global_remove

Close mode closes immediately after accepting.
"""

import json
import os
import socket
import struct
import sys

GLOBALS = [
    (1, "wl_compositor", 4),
    (2, "wl_shm", 1),
    (3, "wl_test", 1),
]


def align4(value: int) -> int:
    return (value + 3) & ~3


def pack_string(value: str) -> bytes:
    raw = value.encode("utf-8")
    return struct.pack("<I", len(raw) + 1) + raw + b"\0" + b"\0" * (align4(len(raw) + 1) - (len(raw) + 1))


def u32(data: bytes, offset: int) -> int:
    return struct.unpack_from("<I", data, offset)[0]


def main() -> int:
    if len(sys.argv) < 3:
        print("usage: fixture_wayland_server.py SOCKET RESULT [normal|close]",
              file=sys.stderr)
        return 2
    socket_path, result_path = sys.argv[1], sys.argv[2]
    mode = sys.argv[3] if len(sys.argv) > 3 else "normal"

    try:
        os.unlink(socket_path)
    except FileNotFoundError:
        pass

    server = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    server.bind(socket_path)
    server.listen(1)
    server.settimeout(10.0)
    conn, _ = server.accept()
    conn.settimeout(10.0)

    if mode == "close":
        conn.close()
        server.close()
        with open(result_path, "w", encoding="utf-8") as stream:
            stream.write("")
        return 0

    registry_id = None
    test_id = None

    def event(object_id: int, opcode: int, body: bytes = b"") -> None:
        conn.sendall(struct.pack("<IHH", object_id, opcode, 8 + len(body)) + body)

    def announce_globals(registry: int) -> None:
        for name, interface, version in GLOBALS:
            body = struct.pack("<I", name) + pack_string(interface) + struct.pack("<I", version)
            event(registry, 0, body)

    result = open(result_path, "a", encoding="utf-8")
    data = bytearray()
    try:
        while True:
            try:
                chunk = conn.recv(65536)
            except (socket.timeout, ConnectionResetError):
                break
            if not chunk:
                break
            data.extend(chunk)
            while len(data) >= 8:
                object_id, opcode, size = struct.unpack_from("<IHH", data, 0)
                if size < 8 or len(data) < size:
                    break
                body = bytes(data[8:size])
                del data[:size]

                if object_id == 1 and opcode == 0:  # wl_display.sync
                    callback = u32(body, 0)
                    event(callback, 0, struct.pack("<I", 0))       # wl_callback.done
                    event(1, 1, struct.pack("<I", callback))      # wl_display.delete_id
                elif object_id == 1 and opcode == 1:  # wl_display.get_registry
                    registry_id = u32(body, 0)
                    announce_globals(registry_id)
                elif registry_id is not None and object_id == registry_id and opcode == 0:
                    # wl_registry.bind: name, interface string, version, id
                    name = u32(body, 0)
                    interface_len = u32(body, 4)
                    interface = body[8:8 + interface_len - 1].decode("utf-8")
                    offset = 8 + align4(interface_len)
                    version = u32(body, offset)
                    new_id = u32(body, offset + 4)
                    if interface == "wl_test":
                        test_id = new_id
                    result.write(json.dumps({
                        "name": name,
                        "interface": interface,
                        "version": version,
                        "id": new_id,
                    }) + "\n")
                    result.flush()
                elif test_id is not None and object_id == test_id and opcode == 0:
                    # wl_test.explode
                    event(1, 0,
                          struct.pack("<I", test_id)
                          + struct.pack("<I", 0)
                          + pack_string("boom"))
                elif test_id is not None and object_id == test_id and opcode == 1:
                    # wl_test.remove_global
                    name = u32(body, 0)
                    if registry_id is not None:
                        event(registry_id, 1, struct.pack("<I", name))
                else:
                    # Unknown request: report an error on the display.
                    event(1, 0,
                          struct.pack("<I", object_id)
                          + struct.pack("<I", 1)
                          + pack_string("unknown request"))
    finally:
        result.close()
        conn.close()
        server.close()
    return 0


if __name__ == "__main__":
    sys.exit(main())
