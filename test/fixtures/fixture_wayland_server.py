#!/usr/bin/env python3
"""Fixture Wayland server for elwl W1/W3 tests.

Usage: fixture_wayland_server.py SOCKET_PATH RESULT_PATH [normal|close]

Normal mode:
  - wl_display.get_registry -> announces wl_compositor, wl_shm, wl_test,
    and zwlr_layer_shell_v1
  - wl_display.sync         -> wl_callback.done + wl_display.delete_id
  - wl_registry.bind        -> appended to RESULT_PATH as JSON
  - wl_test.explode         -> wl_display.error
  - wl_test.remove_global   -> wl_registry.global_remove
  - wl_compositor.create_surface / wl_surface.attach/commit/frame
  - wl_shm.create_pool / wl_shm_pool.create_buffer / wl_buffer.release
  - zwlr_layer_shell_v1.get_layer_surface / layer-surface configure/ack
  - xdg_wm_base ping/pong, xdg_surface, xdg_toplevel configure/close
  - wl_seat capabilities/name, keyboard keymap/key events, pointer events, output

Close mode closes immediately after accepting.
"""

import array
import json
import os
import socket
import struct
import sys
import tempfile

GLOBALS = [
    (1, "wl_compositor", 4),
    (2, "wl_shm", 1),
    (3, "wl_test", 1),
    (4, "zwlr_layer_shell_v1", 5),
    (5, "xdg_wm_base", 7),
    (6, "wl_seat", 9),
    (7, "wl_output", 4),
    (8, "wl_output", 4),
    (9, "ext_workspace_manager_v1", 1),
    (10, "zwlr_foreign_toplevel_manager_v1", 3),
]


def align4(value: int) -> int:
    return (value + 3) & ~3


def pack_string(value: str) -> bytes:
    raw = value.encode("utf-8")
    return struct.pack("<I", len(raw) + 1) + raw + b"\0" + b"\0" * (
        align4(len(raw) + 1) - (len(raw) + 1))


def u32(data: bytes, offset: int) -> int:
    return struct.unpack_from("<I", data, offset)[0]


def s32(data: bytes, offset: int) -> int:
    return struct.unpack_from("<i", data, offset)[0]


def pack_array(values) -> bytes:
    raw = b"".join(struct.pack("<I", value) for value in values)
    return struct.pack("<I", len(raw)) + raw + b"\0" * (align4(len(raw)) - len(raw))


def read_string(data: bytes, offset: int):
    length = u32(data, offset)
    raw = data[offset + 4:offset + 4 + length - 1]
    return raw.decode("utf-8"), offset + 4 + align4(length)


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

    result = open(result_path, "a", encoding="utf-8")
    registry_id = None
    test_id = None
    bound_ids = {}
    surfaces = {}
    pools = {}
    buffers = {}
    layer_surfaces = {}
    layer_shell_id = None
    xdg_wm_id = None
    xdg_surfaces = {}
    xdg_toplevels = {}
    xdg_positioners = {}
    xdg_popups = {}
    seat_id = None
    output_id = None
    output_ids = set()
    workspace_manager_id = None
    workspace_group_ids = set()
    workspace_ids = set()
    foreign_manager_id = None
    foreign_toplevel_ids = set()
    keyboard_ids = set()
    pointer_ids = set()
    latest_surface = None
    pending_fds = []

    def record(kind: str, **fields) -> None:
        result.write(json.dumps({"kind": kind, **fields}) + "\n")
        result.flush()

    def event(object_id: int, opcode: int, body: bytes = b"") -> None:
        conn.sendall(struct.pack("<IHH", object_id, opcode, 8 + len(body))
                     + body)

    def delete_id(object_id: int) -> None:
        event(1, 1, struct.pack("<I", object_id))

    def event_with_fds(object_id: int, opcode: int, body: bytes,
                       fds) -> None:
        packet = struct.pack("<IHH", object_id, opcode, 8 + len(body)) + body
        ancillary = [(socket.SOL_SOCKET, socket.SCM_RIGHTS,
                      array.array("i", fds).tobytes())]
        conn.sendmsg([packet], ancillary)

    def announce_globals(registry: int) -> None:
        for name, interface, version in GLOBALS:
            body = (struct.pack("<I", name) + pack_string(interface)
                    + struct.pack("<I", version))
            event(registry, 0, body)

    def configure_layer_surface(layer_id: int) -> None:
        state = layer_surfaces[layer_id]
        width = state.get("width") or 800
        height = state.get("height") or 50
        event(layer_id, 0,
              struct.pack("<III", 42, width, height))
        state["configured"] = True
        record("layer_configure", id=layer_id, serial=42,
               width=width, height=height)

    def announce_workspace_manager(manager_id: int) -> None:
        group_id, workspace_id = 100, 101
        workspace_group_ids.add(group_id)
        workspace_ids.add(workspace_id)
        event(manager_id, 0, struct.pack("<I", group_id))
        event(manager_id, 1, struct.pack("<I", workspace_id))
        event(group_id, 0, struct.pack("<I", 1))
        event(workspace_id, 0, pack_string("ws-id"))
        event(workspace_id, 1, pack_string("ws-one"))
        event(workspace_id, 2, pack_array([1, 2]))
        event(workspace_id, 3, struct.pack("<I", 1))
        event(workspace_id, 4, struct.pack("<I", 1))
        event(group_id, 3, struct.pack("<I", workspace_id))
        event(manager_id, 2)
        record("workspace_manager", id=manager_id, group=group_id,
               workspace=workspace_id)

    def announce_foreign_toplevels(manager_id: int) -> None:
        ids = (200, 201)
        for index, toplevel_id in enumerate(ids):
            foreign_toplevel_ids.add(toplevel_id)
            event(manager_id, 0, struct.pack("<I", toplevel_id))
            if index == 0:
                event(toplevel_id, 0, pack_string("First"))
                event(toplevel_id, 1, pack_string("app.one"))
                event(toplevel_id, 4, pack_array([0, 2]))
            else:
                event(toplevel_id, 0, pack_string("Second"))
                event(toplevel_id, 1, pack_string("app.two"))
                event(toplevel_id, 4, pack_array([1]))
            event(toplevel_id, 5)
        record("foreign_manager", id=manager_id, toplevels=list(ids))

    def handle(object_id: int, opcode: int, body: bytes) -> None:
        nonlocal registry_id, test_id, layer_shell_id, xdg_wm_id
        nonlocal seat_id, output_id, latest_surface, workspace_manager_id
        nonlocal foreign_manager_id

        if object_id == 1 and opcode == 0:  # wl_display.sync
            callback = u32(body, 0)
            event(callback, 0, struct.pack("<I", 0))
            delete_id(callback)
            return

        if object_id == 1 and opcode == 1:  # wl_display.get_registry
            registry_id = u32(body, 0)
            announce_globals(registry_id)
            return

        if registry_id is not None and object_id == registry_id and opcode == 0:
            name = u32(body, 0)
            interface_len = u32(body, 4)
            interface = body[8:8 + interface_len - 1].decode("utf-8")
            offset = 8 + align4(interface_len)
            version = u32(body, offset)
            new_id = u32(body, offset + 4)
            bound_ids[interface] = new_id
            if interface == "wl_test":
                test_id = new_id
            elif interface == "zwlr_layer_shell_v1":
                layer_shell_id = new_id
            elif interface == "xdg_wm_base":
                xdg_wm_id = new_id
                event(new_id, 0, struct.pack("<I", 77))
                record("xdg_ping", id=new_id, serial=77)
            elif interface == "wl_seat":
                seat_id = new_id
                event(new_id, 1, pack_string("seat0"))
                event(new_id, 0, struct.pack("<I", 3))
                record("seat", id=new_id, name="seat0", capabilities=3)
            elif interface == "ext_workspace_manager_v1":
                workspace_manager_id = new_id
                announce_workspace_manager(new_id)
            elif interface == "zwlr_foreign_toplevel_manager_v1":
                foreign_manager_id = new_id
                announce_foreign_toplevels(new_id)
            elif interface == "wl_output":
                output_id = new_id
                output_ids.add(new_id)
                event(new_id, 0,
                      struct.pack("<iiiiI", 0, 0, 600, 340, 1)
                      + pack_string("Test Make")
                      + pack_string("Model X")
                      + struct.pack("<I", 0))
                event(new_id, 1, struct.pack("<Iiii", 1, 2560, 1440, 60000))
                event(new_id, 2)
                event(new_id, 3, struct.pack("<i", 2))
                event(new_id, 4, pack_string("HDMI-A-1"))
                event(new_id, 5, pack_string("Test Output"))
                record("output", id=new_id)
            result.write(json.dumps({
                "name": name,
                "interface": interface,
                "version": version,
                "id": new_id,
            }) + "\n")
            result.flush()
            return

        if test_id is not None and object_id == test_id and opcode == 0:
            # wl_test.explode
            event(1, 0,
                  struct.pack("<I", test_id)
                  + struct.pack("<I", 0)
                  + pack_string("boom"))
            return

        if test_id is not None and object_id == test_id and opcode == 1:
            # wl_test.remove_global
            name = u32(body, 0)
            if registry_id is not None:
                event(registry_id, 1, struct.pack("<I", name))
            return

        if test_id is not None and object_id == test_id and opcode == 2:
            # wl_test.close_toplevel
            toplevel_id = u32(body, 0)
            if toplevel_id in xdg_toplevels:
                event(toplevel_id, 1)
                record("xdg_close", id=toplevel_id)
            return

        if test_id is not None and object_id == test_id and opcode == 3:
            # wl_test.popup_done
            popup_id = u32(body, 0)
            if popup_id in xdg_popups:
                event(popup_id, 1)
                record("xdg_popup_done", id=popup_id)
            return

        if test_id is not None and object_id == test_id and opcode == 4:
            # wl_test.kb_enter
            keyboard_id = u32(body, 0)
            surface_id = u32(body, 4)
            serial = u32(body, 8)
            event(keyboard_id, 1,
                  struct.pack("<II", serial, surface_id) + pack_array([]))
            record("test_kb_enter", keyboard=keyboard_id,
                   surface=surface_id, serial=serial)
            return

        if test_id is not None and object_id == test_id and opcode == 5:
            # wl_test.kb_leave
            keyboard_id = u32(body, 0)
            surface_id = u32(body, 4)
            serial = u32(body, 8)
            event(keyboard_id, 2, struct.pack("<II", serial, surface_id))
            record("test_kb_leave", keyboard=keyboard_id,
                   surface=surface_id, serial=serial)
            return

        if test_id is not None and object_id == test_id and opcode == 6:
            # wl_test.kb_key
            keyboard_id = u32(body, 0)
            serial = u32(body, 4)
            time = u32(body, 8)
            key = u32(body, 12)
            state = u32(body, 16)
            event(keyboard_id, 3,
                  struct.pack("<IIII", serial, time, key, state))
            record("test_kb_key", keyboard=keyboard_id, serial=serial,
                   time=time, key=key, state=state)
            return

        if test_id is not None and object_id == test_id and opcode == 7:
            # wl_test.ptr_enter
            pointer_id = u32(body, 0)
            surface_id = u32(body, 4)
            serial = u32(body, 8)
            x = s32(body, 12)
            y = s32(body, 16)
            event(pointer_id, 0,
                  struct.pack("<IIii", serial, surface_id, x, y))
            record("test_ptr_enter", pointer=pointer_id,
                   surface=surface_id, serial=serial, x=x, y=y)
            return

        if test_id is not None and object_id == test_id and opcode == 8:
            # wl_test.ptr_leave
            pointer_id = u32(body, 0)
            surface_id = u32(body, 4)
            serial = u32(body, 8)
            event(pointer_id, 1, struct.pack("<II", serial, surface_id))
            record("test_ptr_leave", pointer=pointer_id,
                   surface=surface_id, serial=serial)
            return

        if test_id is not None and object_id == test_id and opcode == 11:
            # wl_test.add_global
            name = u32(body, 0)
            interface, offset = read_string(body, 4)
            version = u32(body, offset)
            GLOBALS.append((name, interface, version))
            if registry_id is not None:
                event(registry_id, 0,
                      struct.pack("<I", name)
                      + pack_string(interface)
                      + struct.pack("<I", version))
            record("global_added", name=name, interface=interface,
                   version=version)
            return

        if test_id is not None and object_id == test_id and opcode == 12:
            # wl_test.foreign_focus
            target = u32(body, 0)
            for toplevel_id in foreign_toplevel_ids:
                if toplevel_id != target:
                    event(toplevel_id, 4, pack_array([]))
                    event(toplevel_id, 5)
            if target in foreign_toplevel_ids:
                event(target, 4, pack_array([2]))
                event(target, 5)
            record("foreign_focus", target=target)
            return

        if test_id is not None and object_id == test_id and opcode == 13:
            # wl_test.foreign_close
            target = u32(body, 0)
            if target in foreign_toplevel_ids:
                event(target, 6)
            record("foreign_close", target=target)
            return

        if test_id is not None and object_id == test_id and opcode == 10:
            # wl_test.layer_configure
            layer_id = u32(body, 0)
            serial = u32(body, 4)
            width = u32(body, 8)
            height = u32(body, 12)
            if layer_id in layer_surfaces:
                event(layer_id, 0, struct.pack("<III", serial, width, height))
                layer_surfaces[layer_id]["configured"] = True
                record("layer_reconfigure", id=layer_id, serial=serial,
                       width=width, height=height)
            return

        if test_id is not None and object_id == test_id and opcode == 9:
            # wl_test.ptr_button
            pointer_id = u32(body, 0)
            serial = u32(body, 4)
            time = u32(body, 8)
            button = u32(body, 12)
            state = u32(body, 16)
            event(pointer_id, 3,
                  struct.pack("<IIII", serial, time, button, state))
            record("test_ptr_button", pointer=pointer_id, serial=serial,
                   time=time, button=button, state=state)
            return

        if xdg_wm_id is not None and object_id == xdg_wm_id:
            if opcode == 0:  # destroy
                record("xdg_wm_destroy", id=object_id)
            elif opcode == 1:  # create_positioner
                positioner_id = u32(body, 0)
                xdg_positioners[positioner_id] = {}
                record("xdg_positioner", id=positioner_id)
            elif opcode == 2:  # get_xdg_surface
                new_id = u32(body, 0)
                surface_id = u32(body, 4)
                xdg_surfaces[new_id] = {
                    "surface": surface_id,
                    "configured": False,
                    "toplevel": None,
                    "popup": None,
                }
                if surface_id in surfaces:
                    surfaces[surface_id]["xdg_surface"] = new_id
                record("xdg_surface", id=new_id, surface=surface_id)
            elif opcode == 3:  # pong
                record("xdg_pong", id=object_id, serial=u32(body, 0))
            return

        if object_id in xdg_surfaces:
            state = xdg_surfaces[object_id]
            if opcode == 0:  # destroy
                record("xdg_surface_destroy", id=object_id)
            elif opcode == 1:  # get_toplevel
                new_id = u32(body, 0)
                state["toplevel"] = new_id
                xdg_toplevels[new_id] = {"xdg_surface": object_id}
                record("xdg_toplevel", id=new_id, xdg_surface=object_id)
            elif opcode == 2:  # get_popup
                popup_id = u32(body, 0)
                parent_id = u32(body, 4)
                positioner_id = u32(body, 8)
                xdg_popups[popup_id] = {
                    "xdg_surface": object_id,
                    "parent": parent_id,
                    "positioner": positioner_id,
                    "configured": False,
                }
                state["popup"] = popup_id
                record("xdg_popup", id=popup_id, parent=parent_id,
                       positioner=positioner_id)
            elif opcode == 3:  # set_window_geometry
                record("xdg_geometry", id=object_id,
                       x=s32(body, 0), y=s32(body, 4),
                       width=s32(body, 8), height=s32(body, 12))
            elif opcode == 4:  # ack_configure
                record("xdg_ack", id=object_id, serial=u32(body, 0))
            return

        if object_id in xdg_toplevels:
            if opcode == 0:
                record("xdg_toplevel_destroy", id=object_id)
            elif opcode == 1:
                record("xdg_parent", id=object_id, parent=u32(body, 0))
            elif opcode == 2:
                title, _ = read_string(body, 0)
                record("xdg_title", id=object_id, title=title)
            elif opcode == 3:
                app_id, _ = read_string(body, 0)
                record("xdg_app_id", id=object_id, app_id=app_id)
            elif opcode == 4:
                record("xdg_show_menu", id=object_id)
            elif opcode == 5:
                record("xdg_move", id=object_id)
            elif opcode == 6:
                record("xdg_resize", id=object_id)
            elif opcode == 7:
                record("xdg_max_size", id=object_id,
                       width=s32(body, 0), height=s32(body, 4))
            elif opcode == 8:
                record("xdg_min_size", id=object_id,
                       width=s32(body, 0), height=s32(body, 4))
            elif opcode == 9:
                record("xdg_maximize", id=object_id)
            elif opcode == 10:
                record("xdg_unmaximize", id=object_id)
            elif opcode == 11:
                record("xdg_fullscreen", id=object_id, output=u32(body, 0))
            elif opcode == 12:
                record("xdg_unfullscreen", id=object_id)
            elif opcode == 13:
                record("xdg_minimize", id=object_id)
            return

        if object_id in xdg_positioners:
            if opcode == 0:
                record("xdg_positioner_destroy", id=object_id)
            elif opcode == 1:
                record("xdg_positioner_size", id=object_id,
                       width=s32(body, 0), height=s32(body, 4))
            elif opcode == 2:
                record("xdg_positioner_anchor_rect", id=object_id,
                       x=s32(body, 0), y=s32(body, 4),
                       width=s32(body, 8), height=s32(body, 12))
            elif opcode == 3:
                record("xdg_positioner_anchor", id=object_id,
                       anchor=u32(body, 0))
            elif opcode == 4:
                record("xdg_positioner_gravity", id=object_id,
                       gravity=u32(body, 0))
            elif opcode == 5:
                record("xdg_positioner_constraint", id=object_id,
                       adjustment=u32(body, 0))
            elif opcode == 6:
                record("xdg_positioner_offset", id=object_id,
                       x=s32(body, 0), y=s32(body, 4))
            elif opcode == 7:
                record("xdg_positioner_reactive", id=object_id)
            elif opcode == 8:
                record("xdg_positioner_parent_size", id=object_id,
                       width=s32(body, 0), height=s32(body, 4))
            elif opcode == 9:
                record("xdg_positioner_parent_configure", id=object_id,
                       serial=u32(body, 0))
            return

        if object_id in xdg_popups:
            state = xdg_popups[object_id]
            if opcode == 0:
                record("xdg_popup_destroy", id=object_id)
            elif opcode == 1:
                record("xdg_popup_grab", id=object_id,
                       seat=u32(body, 0), serial=u32(body, 4))
            elif opcode == 2:
                positioner_id = u32(body, 0)
                token = u32(body, 4)
                record("xdg_popup_reposition", id=object_id,
                       positioner=positioner_id, token=token)
                event(object_id, 2, struct.pack("<I", token))
                event(object_id, 0, struct.pack("<iiii", 10, 20, 100, 50))
                xdg_id = state["xdg_surface"]
                event(xdg_id, 0, struct.pack("<I", 102))
                record("xdg_reconfigure", id=xdg_id, serial=102)
            return

        if object_id == seat_id:
            if opcode == 0:  # get_pointer
                new_id = u32(body, 0)
                pointer_ids.add(new_id)
                surface = latest_surface or 0
                event(new_id, 0, struct.pack("<IIii", 3, surface, 2688, 5248))
                event(new_id, 2, struct.pack("<Iii", 124, 2944, 5504))
                event(new_id, 3, struct.pack("<IIII", 4, 125, 272, 1))
                event(new_id, 4, struct.pack("<IIi", 126, 0, 3840))
                event(new_id, 5)
                event(new_id, 6, struct.pack("<I", 0))
                event(new_id, 7, struct.pack("<II", 127, 0))
                event(new_id, 8, struct.pack("<Ii", 0, 1))
                event(new_id, 9, struct.pack("<Ii", 0, 120))
                event(new_id, 10, struct.pack("<II", 0, 0))
                record("pointer", id=new_id, surface=surface)
            elif opcode == 1:  # get_keyboard
                new_id = u32(body, 0)
                keyboard_ids.add(new_id)
                keymap = b"xkb_keymap { xkb_keycodes { <ESC> = 9; }; };\n"
                fd, path = tempfile.mkstemp(prefix="elwl-keymap-")
                os.write(fd, keymap)
                os.lseek(fd, 0, 0)
                event_with_fds(new_id, 0,
                               struct.pack("<II", 1, len(keymap)), [fd])
                os.close(fd)
                os.unlink(path)
                surface = latest_surface or 0
                if surface:
                    event(new_id, 1,
                          struct.pack("<II", 1, surface) + pack_array([]))
                event(new_id, 3, struct.pack("<IIII", 2, 123, 30, 1))
                event(new_id, 4, struct.pack("<IIIII", 2, 1, 0, 0, 0))
                event(new_id, 5, struct.pack("<ii", 25, 600))
                record("keyboard", id=new_id, surface=surface)
            elif opcode == 2:  # get_touch
                record("touch", id=u32(body, 0))
            elif opcode == 3:  # release
                record("seat_release", id=object_id)
            return

        if object_id in keyboard_ids:
            if opcode == 0:
                record("keyboard_release", id=object_id)
            return

        if object_id in pointer_ids:
            if opcode == 0:  # set_cursor
                record("pointer_cursor", id=object_id,
                       serial=u32(body, 0), surface=u32(body, 4))
            elif opcode == 1:
                record("pointer_release", id=object_id)
            return

        if object_id == output_id:
            if opcode == 0:
                record("output_release", id=object_id)
            return

        if object_id == bound_ids.get("wl_compositor") and opcode == 0:
            new_id = u32(body, 0)
            latest_surface = new_id
            surfaces[new_id] = {"buffer": None, "layer_surface": None}
            record("surface", id=new_id)
            return

        if object_id in surfaces:
            state = surfaces[object_id]
            if opcode == 0:  # attach
                buffer_id = u32(body, 0)
                state["buffer"] = buffer_id or None
                record("surface_attach", surface=object_id,
                       buffer=buffer_id, x=s32(body, 4), y=s32(body, 8))
            elif opcode == 1:  # damage
                record("surface_damage", surface=object_id,
                       x=s32(body, 0), y=s32(body, 4),
                       width=s32(body, 8), height=s32(body, 12))
            elif opcode == 2:  # frame
                callback = u32(body, 0)
                event(callback, 0, struct.pack("<I", 0))
                delete_id(callback)
                record("frame", surface=object_id, callback=callback)
            elif opcode == 3:  # commit
                layer_id = state.get("layer_surface")
                xdg_id = state.get("xdg_surface")
                if layer_id is not None and not layer_surfaces[layer_id].get(
                        "configured"):
                    configure_layer_surface(layer_id)
                elif xdg_id is not None and not xdg_surfaces[xdg_id].get(
                        "configured"):
                    popup_id = xdg_surfaces[xdg_id].get("popup")
                    toplevel_id = xdg_surfaces[xdg_id].get("toplevel")
                    if popup_id is not None:
                        event(popup_id, 0, struct.pack("<iiii",
                                                      10, 20, 100, 50))
                        event(xdg_id, 0, struct.pack("<I", 101))
                        xdg_surfaces[xdg_id]["configured"] = True
                        xdg_popups[popup_id]["configured"] = True
                        record("xdg_popup_configure", id=popup_id,
                               xdg_surface=xdg_id, serial=101,
                               x=10, y=20, width=100, height=50)
                    elif toplevel_id is not None:
                        event(toplevel_id, 3, pack_array([1, 2, 3, 4]))
                        event(toplevel_id, 2, struct.pack("<ii", 800, 600))
                        event(toplevel_id, 0,
                              struct.pack("<ii", 640, 480)
                              + pack_array([1, 4]))
                        event(xdg_id, 0, struct.pack("<I", 99))
                        xdg_surfaces[xdg_id]["configured"] = True
                        record("xdg_configure", id=xdg_id,
                               toplevel=toplevel_id, serial=99,
                               width=640, height=480)
                elif state.get("buffer"):
                    buffer_id = state["buffer"]
                    state["buffer"] = None
                    event(buffer_id, 0)
                    record("buffer_release", buffer=buffer_id)
                record("surface_commit", surface=object_id,
                       layer_surface=layer_id)
            elif opcode == 4:  # destroy
                record("surface_destroy", surface=object_id)
            elif opcode == 5:  # set_buffer_scale
                record("surface_scale", surface=object_id,
                       scale=s32(body, 0))
            return

        if object_id == bound_ids.get("wl_shm") and opcode == 0:
            new_id = u32(body, 0)
            size = u32(body, 4)
            fd = pending_fds.pop(0) if pending_fds else None
            fd_size = os.fstat(fd).st_size if fd is not None else None
            if fd is not None:
                os.close(fd)
            pools[new_id] = {"size": size, "fd_size": fd_size}
            record("pool", id=new_id, size=size, fd_size=fd_size)
            return

        if object_id in pools and opcode == 0:
            new_id = u32(body, 0)
            buffers[new_id] = {
                "pool": object_id,
                "offset": s32(body, 4),
                "width": s32(body, 8),
                "height": s32(body, 12),
                "stride": s32(body, 16),
                "format": u32(body, 20),
            }
            record("buffer", id=new_id, pool=object_id,
                   width=s32(body, 8), height=s32(body, 12),
                   stride=s32(body, 16), format=u32(body, 20))
            return

        if object_id in pools and opcode == 1:  # wl_shm_pool.destroy
            record("pool_destroy", id=object_id)
            return

        if object_id in buffers:
            if opcode == 0:  # wl_buffer.destroy
                record("buffer_destroy", id=object_id)
            return

        if layer_shell_id is not None and object_id == layer_shell_id:
            if opcode == 0:  # get_layer_surface
                new_id = u32(body, 0)
                surface_id = u32(body, 4)
                output_id = u32(body, 8)
                layer = u32(body, 12)
                namespace, _ = read_string(body, 16)
                layer_surfaces[new_id] = {
                    "surface": surface_id,
                    "output": output_id,
                    "layer": layer,
                    "namespace": namespace,
                    "configured": False,
                }
                if surface_id in surfaces:
                    surfaces[surface_id]["layer_surface"] = new_id
                record("layer_surface", id=new_id, surface=surface_id,
                       output=output_id, layer=layer, namespace=namespace)
            elif opcode == 3:  # destroy
                record("layer_shell_destroy", id=object_id)
            return

        if object_id in layer_surfaces:
            state = layer_surfaces[object_id]
            if opcode == 0:  # set_size
                state["width"] = u32(body, 0)
                state["height"] = u32(body, 4)
                record("layer_size", id=object_id,
                       width=state["width"], height=state["height"])
            elif opcode == 1:  # set_anchor
                state["anchor"] = u32(body, 0)
                record("layer_anchor", id=object_id, anchor=state["anchor"])
            elif opcode == 2:  # set_exclusive_zone
                state["exclusive_zone"] = s32(body, 0)
                record("layer_exclusive_zone", id=object_id,
                       zone=state["exclusive_zone"])
            elif opcode == 3:  # set_margin
                state["margin"] = [s32(body, 0), s32(body, 4),
                                   s32(body, 8), s32(body, 12)]
                record("layer_margin", id=object_id, margin=state["margin"])
            elif opcode == 4:  # set_keyboard_interactivity
                state["keyboard"] = u32(body, 0)
                record("layer_keyboard", id=object_id,
                       mode=state["keyboard"])
            elif opcode == 5:  # get_popup
                record("layer_popup", id=object_id, popup=u32(body, 0))
            elif opcode == 6:  # ack_configure
                state["acked"] = u32(body, 0)
                record("layer_ack", id=object_id, serial=state["acked"])
            elif opcode == 7:  # destroy
                record("layer_destroy", id=object_id)
            elif opcode == 8:  # set_layer
                state["layer"] = u32(body, 0)
                record("layer_set", id=object_id, layer=state["layer"])
            elif opcode == 9:  # set_exclusive_edge
                state["exclusive_edge"] = u32(body, 0)
                record("layer_exclusive_edge", id=object_id,
                       edge=state["exclusive_edge"])
            return

        if object_id in output_ids and opcode == 0:
            # wl_output.release
            output_ids.discard(object_id)
            record("output_release", id=object_id)
            return

        if object_id == workspace_manager_id:
            if opcode == 0:
                record("workspace_manager_commit", id=object_id)
            elif opcode == 1:
                record("workspace_manager_stop", id=object_id)
                event(object_id, 3)
            return

        if object_id in workspace_group_ids:
            if opcode == 0:
                name, _ = read_string(body, 0)
                record("workspace_group_create", id=object_id, name=name)
            elif opcode == 1:
                record("workspace_group_destroy", id=object_id)
            return

        if object_id in workspace_ids:
            if opcode == 0:
                record("workspace_destroy", id=object_id)
            elif opcode == 1:
                record("workspace_activate", id=object_id)
            elif opcode == 2:
                record("workspace_deactivate", id=object_id)
            elif opcode == 3:
                record("workspace_assign", id=object_id,
                       group=u32(body, 0))
            elif opcode == 4:
                record("workspace_remove", id=object_id)
            return

        if object_id == foreign_manager_id and opcode == 0:
            record("foreign_manager_stop", id=object_id)
            event(object_id, 1)
            return

        if object_id in foreign_toplevel_ids:
            record("foreign_request", id=object_id, opcode=opcode)
            return

        # Unknown request: report an error on the display.
        event(1, 0,
              struct.pack("<I", object_id)
              + struct.pack("<I", 1)
              + pack_string("unknown request"))

    data = bytearray()
    try:
        while True:
            try:
                chunk, ancdata, _flags, _addr = conn.recvmsg(
                    65536, socket.CMSG_SPACE(4 * 16))
            except (socket.timeout, ConnectionResetError):
                break
            if not chunk:
                break
            for level, ctype, cdata in ancdata:
                if (level == socket.SOL_SOCKET
                        and ctype == socket.SCM_RIGHTS):
                    received = array.array("i")
                    usable = len(cdata) - (len(cdata) % received.itemsize)
                    received.frombytes(cdata[:usable])
                    pending_fds.extend(received.tolist())
            data.extend(chunk)
            while len(data) >= 8:
                object_id, opcode, size = struct.unpack_from("<IHH", data, 0)
                if size < 8 or len(data) < size:
                    break
                body = bytes(data[8:size])
                del data[:size]
                try:
                    handle(object_id, opcode, body)
                except Exception as error:  # noqa: BLE001 - fixture diagnostics
                    record("fixture_error", object=object_id, opcode=opcode,
                           error=repr(error))
                    raise
    finally:
        result.close()
        conn.close()
        server.close()
        for fd in pending_fds:
            try:
                os.close(fd)
            except OSError:
                pass
    return 0


if __name__ == "__main__":
    sys.exit(main())
