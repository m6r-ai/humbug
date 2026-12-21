"""Serve a mindspace to a window started by something else, for the window's end-to-end tests."""

import argparse
import asyncio
import os
import secrets
import sys

# pylint: disable=unused-import
import syntax.parser_imports
# pylint: enable=unused-import

from ui.ui_backend import UIBackend
from ui.ui_file_watcher import UIFileWatcher
from ui.ui_server import UIServer


async def _wait_for_input_to_close() -> None:
    """Wait until whatever started this process closes its input."""
    loop = asyncio.get_running_loop()
    reader = asyncio.StreamReader()
    await loop.connect_read_pipe(lambda: asyncio.StreamReaderProtocol(reader), sys.stdin)
    while await reader.read(4096):
        pass


async def serve(mindspace_path: str) -> int:
    """
    Serve a mindspace as `python -m ui` does, but print the window's address instead of starting the window.

    A folder that is not a mindspace is made one first.

    The address is printed as one line, `HUMBUG_UI_URL=<address>`, and the
    server runs until the window asks Humbug to quit or this process's input
    is closed.

    Args:
        mindspace_path: The mindspace to open.

    Returns:
        The process exit status.
    """
    backend = UIBackend(os.path.expanduser("~/.humbug/mindspace.json"))
    if not backend.is_mindspace(mindspace_path):
        backend.create_mindspace(mindspace_path)

    backend.open_mindspace(mindspace_path)
    token = secrets.token_urlsafe(32)
    file_watcher = UIFileWatcher()
    server = UIServer(backend, token, file_watcher)
    backend.watch_settings(file_watcher.watch_file, server.settings_changed)
    try:
        port = await server.start()
        print(f"HUMBUG_UI_URL=ws://127.0.0.1:{port}/ws?token={token}", flush=True)
        closed = asyncio.create_task(_wait_for_input_to_close())
        quit_asked = asyncio.create_task(server.wait_for_quit())
        await asyncio.wait({closed, quit_asked}, return_when=asyncio.FIRST_COMPLETED)
        quit_asked.cancel()

    finally:
        await server.close()
        backend.shut_down(server.current_by_column())

    return 0


def main() -> int:
    """Serve the mindspace named on the command line."""
    parser = argparse.ArgumentParser(
        prog="python -m tools.ui_test_server",
        description="Serve a mindspace to a Humbug window started by a test.",
    )
    parser.add_argument("mindspace", help="the mindspace to serve")
    args = parser.parse_args()
    return asyncio.run(serve(args.mindspace))
