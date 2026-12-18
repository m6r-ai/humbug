import argparse
import asyncio
import logging
import os
import secrets
import signal
import sys

from ai_tool_setup import set_ai_system_prompt
from mindspace.mindspace_error import MindspaceError

from ui.ui_backend import UIBackend
from ui.ui_server import UIServer


HOME_CONFIG_PATH = os.path.expanduser("~/.humbug/mindspace.json")
SHUTDOWN_GRACE_SECONDS = 2.0


async def run(mindspace_path: str | None) -> int:
    """
    Open a mindspace and serve it until the process is asked to stop.

    Args:
        mindspace_path: The mindspace to open, or None for the last one opened.

    Returns:
        The process exit status.
    """
    backend = UIBackend(HOME_CONFIG_PATH)
    path = mindspace_path or backend.last_mindspace()
    if path is None:
        print("No mindspace given, and none was opened before.", file=sys.stderr)
        return 1

    try:
        backend.open_mindspace(path)

    except MindspaceError as e:
        print(f"Cannot open the mindspace at {path}: {e}", file=sys.stderr)
        return 1

    token = secrets.token_urlsafe(32)
    server = UIServer(backend.mindspace().contexts(), token)
    stop = asyncio.Event()
    loop = asyncio.get_running_loop()
    for signal_number in (signal.SIGINT, signal.SIGTERM):
        try:
            loop.add_signal_handler(signal_number, stop.set)

        except NotImplementedError:
            # Windows has no loop signal handlers.  From Python 3.11, Ctrl+C still
            # ends the run cleanly: asyncio.run cancels this task, so the finally
            # block below still shuts down.
            pass

    try:
        port = await server.start()
        print(f"ws://127.0.0.1:{port}/ws?token={token}", flush=True)
        await stop.wait()

    finally:
        await server.close()
        backend.shut_down()

        # Shutting down asks each terminal's process to end on the event loop.
        # Give those requests a moment to run before asyncio.run cancels them.
        pending = [task for task in asyncio.all_tasks() if task is not asyncio.current_task()]
        if pending:
            await asyncio.wait(pending, timeout=SHUTDOWN_GRACE_SECONDS)

    return 0


def main() -> int:
    """Run the UI server for the mindspace named on the command line."""
    parser = argparse.ArgumentParser(prog="python -m ui", description="Serve a Humbug mindspace to the Humbug UI.")
    parser.add_argument("mindspace", nargs="?", help="the mindspace to open (default: the last one opened)")
    args = parser.parse_args()

    logging.basicConfig(level=logging.INFO, format="%(asctime)s - %(name)s - %(levelname)s - %(message)s")
    set_ai_system_prompt()
    return asyncio.run(run(args.mindspace))


if __name__ == "__main__":
    sys.exit(main())
