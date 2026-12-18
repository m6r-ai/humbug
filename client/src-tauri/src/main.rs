// Stop a release build on Windows from opening a console window as well as the app's.
#![cfg_attr(not(debug_assertions), windows_subsystem = "windows")]

use std::process::ExitCode;

use tauri::{WebviewUrl, WebviewWindowBuilder};

/// The environment variable `python -m ui` passes the backend's address in.
const URL_VARIABLE: &str = "HUMBUG_UI_URL";

/// Return true if the address is safe to place inside a JavaScript string literal.
///
/// The backend's address is a loopback WebSocket URL with a URL-safe token, so
/// anything outside those characters means the window was not started by Humbug.
fn is_plain_url(url: &str) -> bool {
    url.starts_with("ws://127.0.0.1:")
        && url
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || ":/?=._~-".contains(c))
}

fn main() -> ExitCode {
    let url = match std::env::var(URL_VARIABLE) {
        Ok(url) if is_plain_url(&url) => url,
        _ => {
            eprintln!("The Humbug window is opened by running: python -m ui");
            return ExitCode::FAILURE;
        }
    };

    let script = format!("window.__HUMBUG_UI_URL__ = \"{url}\";");
    let result = tauri::Builder::default()
        .setup(move |app| {
            WebviewWindowBuilder::new(app, "main", WebviewUrl::default())
                .title("Humbug")
                .inner_size(1280.0, 800.0)
                .min_inner_size(480.0, 320.0)
                .initialization_script(&script)
                .build()?;
            Ok(())
        })
        .run(tauri::generate_context!());

    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("The Humbug window failed: {error}");
            ExitCode::FAILURE
        }
    }
}
