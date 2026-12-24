mod browse;
mod http;
mod size;

use http::Response;
pub use http::{serve, start};
use maud::{Markup, PreEscaped, html};

use crate::typer::TypedProgram;
use std::sync::{Arc, Mutex};

/// The program the server serves, shared with whoever compiles it: the CLI
/// hands over sole ownership, while the LSP keeps a handle and swaps in a
/// whole new program on every recompile.
pub type SharedProgram = Arc<Mutex<Option<Box<TypedProgram>>>>;

fn render_head() -> Markup {
    html! {
        head {
            meta charset="UTF-8";
            meta name="viewport" content="width=device-width, initial-scale=1.0";
            title { "k1 program" }
            style { (PreEscaped(include_str!("server/server.css"))) }
        }
    }
}

fn render_site_header(active: &str) -> Markup {
    html! {
        header .site-header {
            h1 { "k1 program" }
            nav .site-nav {
                a .active[active == "browse"] href="/ns" { "browse" }
                a .active[active == "size"] href="/size" { "size" }
            }
        }
    }
}

fn handle_request(k1: &mut TypedProgram, path: &str) -> Response {
    let path = path.split('?').next().unwrap();
    let segments: Vec<&str> = path[1..].split('/').collect();
    match segments[0] {
        "" | "ns" => {
            let ns_path: Vec<&str> =
                segments[1..].iter().copied().filter(|s| !s.is_empty()).collect();
            match browse::render_page(k1, &ns_path) {
                Some(markup) => Response::Html(markup.0),
                None => Response::NotFound,
            }
        }
        "size" => Response::Html(size::render_page(k1).0),
        "functions" => {
            let functions: Vec<String> = k1
                .function_iter()
                .map(|(id, tf)| k1.function_signature_to_string(&tf.signature(), Some(id)))
                .collect();
            Response::Text(functions.join("\n"))
        }
        _ => Response::NotFound,
    }
}
