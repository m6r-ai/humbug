import asyncio
import glob
import os
import platform
import sys


URL_VARIABLE = "HUMBUG_UI_URL"
CLIENT_DIR = os.path.normpath(os.path.join(os.path.dirname(__file__), "..", "..", "client"))


CLOSE_SECONDS = 5.0
ARCHITECTURES = {"x86_64": "x64", "amd64": "x64", "aarch64": "arm64", "arm64": "arm64"}


def window_app_path(client_dir: str = CLIENT_DIR) -> str | None:
    """
    Return the built window app for this machine, or None if it has not been built.

    The app is packaged into `out/Humbug-<platform>-<architecture>`.  The
    build for this machine's architecture is preferred, and another built for
    this platform is used when there is none, as when Python runs translated
    on a machine of another architecture.

    Args:
        client_dir: The client project the app is built in.

    Returns:
        The path of the app's executable, or None.
    """
    machine = platform.machine().lower()
    folders = sorted(glob.glob(os.path.join(client_dir, "out", f"Humbug-{sys.platform}-*")))
    preferred = os.path.join(client_dir, "out", f"Humbug-{sys.platform}-{ARCHITECTURES.get(machine, machine)}")
    for folder in sorted(folders, key=lambda folder: folder != preferred):
        if sys.platform == "darwin":
            path = os.path.join(folder, "Humbug.app", "Contents", "MacOS", "humbug")

        else:
            path = os.path.join(folder, "humbug.exe" if sys.platform == "win32" else "humbug")

        if os.path.isfile(path):
            return path

    return None


async def run_window(app_path: str, url: str, close_seconds: float = CLOSE_SECONDS) -> int:
    """
    Open the window on the backend at url, and wait for the user to close it.

    The address is passed in the environment rather than on the command line,
    because it carries the token, and other users can see a process's arguments.
    If the wait is cancelled, the window is closed too: its input is closed,
    which tells it Humbug has stopped so it closes without asking the user, and
    it is ended if it has not closed within close_seconds.

    Args:
        app_path: The window app's executable.
        url: The backend's WebSocket address, with its token.
        close_seconds: How long the window is given to close itself.

    Returns:
        The window's exit status.
    """
    process = await asyncio.create_subprocess_exec(
        app_path, stdin=asyncio.subprocess.PIPE, env={**os.environ, URL_VARIABLE: url}
    )
    try:
        return await process.wait()

    except asyncio.CancelledError:
        if process.returncode is None:
            if process.stdin is not None:
                process.stdin.close()

            try:
                await asyncio.wait_for(process.wait(), close_seconds)

            except TimeoutError:
                process.kill()
                await process.wait()

        raise
