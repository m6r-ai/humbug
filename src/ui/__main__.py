import argparse
import asyncio
import logging
import os
import secrets
import signal
import sys

# pylint: disable=unused-import
import syntax.parser_imports
# pylint: enable=unused-import

from ai_tool_setup import set_ai_system_prompt
from mindspace.mindspace_error import MindspaceError

from ui.ui_backend import UIBackend
from ui.ui_file_watcher import UIFileWatcher
from ui.ui_server import UIServer, cannot_open_message
from ui.ui_window import run_window, window_app_path


HOME_CONFIG_PATH = os.path.expanduser("~/.humbug/mindspace.json")
SHUTDOWN_GRACE_SECONDS = 2.0


async def run(mindspace_path: str | None) -> int:
    """
    Open a mindspace and show it in the window until the user quits, the window
    closes, or the process is asked to stop.

    With no mindspace to open, or one that cannot be opened, the window starts
    without one, and the user chooses one there.

    Args:
        mindspace_path: The mindspace to open, or None for the last one opened.

    Returns:
        The process exit status.
    """
    app_path = window_app_path()
    if app_path is None:
        print("The Humbug window has not been built.  Build it with:", file=sys.stderr)
        print("    cd client && npm install && npm run app:build", file=sys.stderr)
        return 1

    backend = UIBackend(HOME_CONFIG_PATH)
    path = mindspace_path or backend.last_mindspace()
    problem: str | None = None
    if path is not None:
        try:
            backend.open_mindspace(path)

        except MindspaceError as e:
            problem = cannot_open_message(path, e)
            print(problem, file=sys.stderr)

    token = secrets.token_urlsafe(32)
    file_watcher = UIFileWatcher()
    server = UIServer(backend, token, file_watcher)
    # The mindspace asked for by name is reported in the window too; the last one opened, quietly not reopened, is not.
    if problem is not None and mindspace_path is not None:
        server.report_startup_problem(problem)

    backend.watch_settings(file_watcher.watch_file, server.settings_changed)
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
        window = asyncio.create_task(run_window(app_path, f"ws://127.0.0.1:{port}/ws?token={token}"))
        stopped = asyncio.create_task(stop.wait())
        quit_asked = asyncio.create_task(server.wait_for_quit())
        await asyncio.wait({window, stopped, quit_asked}, return_when=asyncio.FIRST_COMPLETED)
        stopped.cancel()
        quit_asked.cancel()
        window.cancel()
        await asyncio.gather(window, stopped, quit_asked, return_exceptions=True)

    finally:
        await server.close()
        backend.shut_down(server.current_by_column())

        # Shutting down asks each terminal's process to end on the event loop.
        # Give those requests a moment to run before asyncio.run cancels them.
        pending = [task for task in asyncio.all_tasks() if task is not asyncio.current_task()]
        if pending:
            await asyncio.wait(pending, timeout=SHUTDOWN_GRACE_SECONDS)

    return 0


def main() -> int:
    """Open the mindspace named on the command line in the Humbug window."""
    parser = argparse.ArgumentParser(prog="python -m ui", description="Open a Humbug mindspace in the Humbug window.")
    parser.add_argument("mindspace", nargs="?", help="the mindspace to open (default: the last one opened)")
    args = parser.parse_args()

    logging.basicConfig(level=logging.INFO, format="%(asctime)s - %(name)s - %(levelname)s - %(message)s")
    set_ai_system_prompt()
    return asyncio.run(run(args.mindspace))


if __name__ == "__main__":
    sys.exit(main())
