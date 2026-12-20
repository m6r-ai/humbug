"""Tests for finding and running the window app."""

import asyncio
import os
import stat
import sys

import pytest

from ui.ui_window import URL_VARIABLE, run_window, window_app_path


unix_only = pytest.mark.skipif(sys.platform == "win32", reason="the stand-in window is a shell script")


def _built_app(client_dir, architecture: str) -> str:
    """Create the file a window app packaged for this platform would be, and return its path."""
    folder = client_dir / "out" / f"Humbug-{sys.platform}-{architecture}"
    if sys.platform == "darwin":
        path = folder / "Humbug.app" / "Contents" / "MacOS" / "humbug"

    else:
        path = folder / ("humbug.exe" if sys.platform == "win32" else "humbug")

    path.parent.mkdir(parents=True)
    path.write_text("")
    return str(path)


def _script(tmp_path, body: str) -> str:
    """Write an executable shell script standing in for the window, and return its path."""
    path = tmp_path / "window.sh"
    path.write_text("#!/bin/sh\n" + body)
    path.chmod(path.stat().st_mode | stat.S_IXUSR)
    return str(path)


class TestWindowAppPath:
    """Finding the built window app."""

    def test_finds_the_packaged_app(self, tmp_path):
        """The app packaged for this platform is found."""
        path = _built_app(tmp_path, "x64")
        assert window_app_path(str(tmp_path)) == path

    def test_prefers_the_build_for_this_machines_architecture(self, tmp_path, monkeypatch):
        """With builds for two architectures, the one for this machine is used."""
        monkeypatch.setattr("platform.machine", lambda: "aarch64")
        _built_app(tmp_path, "x64")
        path = _built_app(tmp_path, "arm64")
        assert window_app_path(str(tmp_path)) == path

    def test_an_unbuilt_client_has_no_app(self, tmp_path):
        """With nothing built, there is no app to run."""
        assert window_app_path(str(tmp_path)) is None


@unix_only
class TestRunWindow:
    """Running the window app."""

    def test_the_window_is_given_the_address_in_its_environment(self, tmp_path):
        """The window finds the backend's address in its environment, not its arguments."""
        record = tmp_path / "record.txt"
        app = _script(tmp_path, f'printf "%s|%s" "${URL_VARIABLE}" "$#" > "{record}"\n')

        status = asyncio.run(run_window(app, "ws://127.0.0.1:1/ws?token=t"))

        assert status == 0
        assert record.read_text() == "ws://127.0.0.1:1/ws?token=t|0"

    def test_returns_the_window_exit_status(self, tmp_path):
        """The window's exit status is returned when it closes."""
        app = _script(tmp_path, "exit 3\n")
        assert asyncio.run(run_window(app, "ws://127.0.0.1:1/ws?token=t")) == 3

    def test_cancelling_closes_the_windows_input_so_it_closes_itself(self, tmp_path):
        """A window still open when the wait is cancelled is told by the end of its input, and closes."""
        started = tmp_path / "started"
        record = tmp_path / "record.txt"
        app = _script(tmp_path, f'touch "{started}"\ncat > /dev/null\necho closed > "{record}"\n')

        async def cancel_while_open() -> None:
            task = asyncio.create_task(run_window(app, "ws://127.0.0.1:1/ws?token=t"))
            while not os.path.exists(started):
                await asyncio.sleep(0.01)

            task.cancel()
            with pytest.raises(asyncio.CancelledError):
                await asyncio.wait_for(task, 5)

        asyncio.run(cancel_while_open())
        assert record.read_text() == "closed\n"

    def test_a_window_that_does_not_close_itself_is_ended(self, tmp_path):
        """A window that ignores the end of its input is ended once it has had time to close."""
        started = tmp_path / "started"
        app = _script(tmp_path, f'touch "{started}"\nexec sleep 30\n')

        async def cancel_while_open() -> None:
            task = asyncio.create_task(run_window(app, "ws://127.0.0.1:1/ws?token=t", close_seconds=0.2))
            while not os.path.exists(started):
                await asyncio.sleep(0.01)

            task.cancel()
            with pytest.raises(asyncio.CancelledError):
                await asyncio.wait_for(task, 5)

        asyncio.run(cancel_while_open())
