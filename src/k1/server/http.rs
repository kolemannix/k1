//! TCP transport: connection threads, request parsing and response writing.

use super::SharedProgram;
use crate::compiler::{HOST_TARGET, Platform};
use std::io::{Read, Write};
use std::net::{TcpListener, TcpStream};
use std::time::Duration;

pub enum Response {
    Html(String),
    Text(String),
    NotFound,
    /// No compiled program behind the server (yet)
    Unavailable,
}

fn bind_open_port() -> Option<(TcpListener, u16)> {
    for port in 8080..8180 {
        if let Ok(listener) = TcpListener::bind(("127.0.0.1", port)) {
            return Some((listener, port));
        }
    }
    None
}

fn open_tab_when_program_ready(k1: &SharedProgram, url: &str) {
    loop {
        let ready = k1
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .as_deref()
            .is_some_and(|k1| k1.primary_module_completed());
        if ready {
            break;
        }
        std::thread::sleep(Duration::from_millis(500));
    }
    let opener = if HOST_TARGET.platform() == Platform::PosixMacos { "open" } else { "xdg-open" };
    match std::process::Command::new(opener).arg(url).status() {
        Ok(status) if status.success() => {}
        Ok(status) => eprintln!("{opener} {url} exited with {status}"),
        Err(e) => eprintln!("could not launch {opener} {url}: {e}"),
    }
}

/// Serve on the calling thread, opening a browser tab once the program is
/// ready (the CLI `k1 server` path).
pub fn serve(k1: SharedProgram) {
    let Some((listener, url)) = bind_and_announce() else { return };
    {
        let k1 = k1.clone();
        std::thread::spawn(move || open_tab_when_program_ready(&k1, &url));
    }
    accept_loop(k1, listener)
}

/// Spawn the accept loop on its own thread and return the server's url; no
/// browser tab (the LSP path, which reports the url to the client instead).
pub fn start(k1: SharedProgram) -> Option<String> {
    let (listener, url) = bind_and_announce()?;
    std::thread::spawn(move || accept_loop(k1, listener));
    Some(url)
}

fn bind_and_announce() -> Option<(TcpListener, String)> {
    let Some((listener, port)) = bind_open_port() else {
        eprintln!("k1 server: no open port on 127.0.0.1 in 8080..8180");
        return None;
    };
    let url = format!("http://127.0.0.1:{port}");
    eprintln!("k1 server running on {url}");
    Some((listener, url))
}

/// One thread per connection; the compiler is locked per request
fn accept_loop(k1: SharedProgram, listener: TcpListener) {
    for stream in listener.incoming() {
        match stream {
            Ok(stream) => {
                let k1 = k1.clone();
                std::thread::spawn(move || handle_client(&k1, stream));
            }
            Err(e) => eprintln!("Connection failed: {}", e),
        }
    }
}

fn handle_client(k1: &SharedProgram, mut stream: TcpStream) {
    let mut buffer = Vec::new();
    let mut chunk = [0u8; 4096];

    loop {
        // Parse one request from the front of the buffer, reading as needed
        let (path, header_len) = loop {
            let mut headers = [httparse::EMPTY_HEADER; 64];
            let mut req = httparse::Request::new(&mut headers);
            match req.parse(&buffer) {
                Ok(httparse::Status::Complete(header_len)) => {
                    break (req.path.unwrap().to_string(), header_len);
                }
                Ok(httparse::Status::Partial) => {} // fall through and read more
                Err(e) => {
                    eprintln!("bad request: {e}");
                    return;
                }
            }
            let Ok(n) = stream.read(&mut chunk) else {
                return;
            };
            if n == 0 {
                return; // client closed the connection
            }
            buffer.extend_from_slice(&chunk[..n]);
        };

        let response = {
            // A panicked request poisons the lock; keep serving anyway
            let mut guard = k1.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
            match guard.as_deref_mut() {
                Some(k1) if k1.primary_module_completed() => super::handle_request(k1, &path),
                _ => Response::Unavailable,
            }
        };
        write_response(&mut stream, &response);

        // Consume this request so the next one starts at the front
        buffer.drain(..header_len);
    }
}

fn write_response(stream: &mut TcpStream, response: &Response) {
    let (status, content_type, body) = match response {
        Response::Html(body) => ("200 OK", "text/html", body.as_str()),
        Response::Text(body) => ("200 OK", "text/plain", body.as_str()),
        Response::NotFound => ("404 NOT FOUND", "text/plain", ""),
        Response::Unavailable => (
            "503 SERVICE UNAVAILABLE",
            "text/plain",
            "no compiled program yet; reload after the next successful compile",
        ),
    };
    let result = write!(
        stream,
        "HTTP/1.1 {status}\r\nContent-Type: {content_type}\r\nContent-Length: {}\r\n\r\n{body}",
        body.len()
    );
    if let Err(e) = result {
        eprintln!("tcp write error: {e}")
    }
}
