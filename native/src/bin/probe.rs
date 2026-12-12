//! Line-delimited JSON interface for differential tests. No Emacs dependency at runtime.
use std::io::{self, BufRead};
use std::sync::atomic::AtomicBool;
use serde::Deserialize;

#[derive(Deserialize)]
struct Request {
    a: String,
    b: String,
    #[serde(flatten)]
    options: codediff_native::Options,
}

fn main() {
    for line in io::stdin().lock().lines().map_while(Result::ok) {
        match serde_json::from_str::<Request>(&line) {
            Ok(r) => println!("{}",codediff_native::run(r.a,r.b,r.options,&AtomicBool::new(false))),
            Err(e) => println!("{}",serde_json::json!({"error": e.to_string()})),
        }
    }
}
