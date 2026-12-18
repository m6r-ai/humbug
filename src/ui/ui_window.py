import asyncio
import os
import sys


URL_VARIABLE = "HUMBUG_UI_URL"
CLIENT_DIR = os.path.normpath(os.path.join(os.path.dirname(__file__), "..", "..", "client"))


def window_app_path(client_dir: str = CLIENT_DIR) -> str | None:
    """
    Return the built window app, or None if it has not been built.

    Args:
        client_dir: The client project the app is built in.

    Returns:
        The path of the app's executable, or None.
    """
    name = "humbug-ui.exe" if sys.platform == "win32" else "humbug-ui"
    path = os.path.join(client_dir, "src-tauri", "target", "release", name)
    return path if os.path.isfile(path) else None


async def run_window(app_path: str, url: str) -> int:
    """
    Open the window on the backend at url, and wait for the user to close it.

    The address is passed in the environment rather than on the command line,
    because it carries the token, and other users can see a process's arguments.
    If the wait is cancelled, the window is closed too.

    Args:
        app_path: The window app's executable.
        url: The backend's WebSocket address, with its token.

    Returns:
        The window's exit status.
    """
    process = await asyncio.create_subprocess_exec(app_path, env={**os.environ, URL_VARIABLE: url})
    try:
        return await process.wait()

    except asyncio.CancelledError:
        if process.returncode is None:
            process.terminate()
            await process.wait()

        raise
