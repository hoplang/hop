use std::collections::HashMap;
use std::io::{BufRead, BufReader, Write};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc::{Receiver, RecvTimeoutError, channel};
use std::time::{Duration, Instant};

use serde::de::DeserializeOwned;
use serde_json::{Value, json};

const LAUNCH: &str = r#"trap "" INT TERM HUP
profile=$(mktemp -d "${TMPDIR:-/tmp}/chromium-runner-XXXXXX") || exit 1
chromium --headless --no-sandbox --user-data-dir="$profile" --remote-debugging-pipe about:blank 3<&0 4>&1 </dev/null >/dev/null 2>&1
rm -rf "$profile""#;

const REPLY_TIMEOUT: Duration = Duration::from_secs(10);

const LIMIT_MARGIN: Duration = Duration::from_secs(1);

const BASE64: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

const ORIGIN: &str = "http://chromium-runner.test";

pub struct Chromium {
    child: Child,
    stdin: Option<ChildStdin>,
    messages: Receiver<Vec<u8>>,
    session: Option<String>,
    last_id: u64,
    crashed: bool,
    limit: Duration,
    files: HashMap<String, ServedFile>,
}

struct ServedFile {
    content_type: &'static str,
    body: String,
}

impl Chromium {
    pub fn start(limit: Duration) -> Chromium {
        let mut child = Command::new("sh")
            .args(["-c", LAUNCH])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .expect("the browser starts from sh");
        let stdin = child.stdin.take();
        let mut stdout = BufReader::new(child.stdout.take().unwrap());
        let (sender, messages) = channel();
        // A message is JSON that ends in a zero byte.
        std::thread::spawn(move || {
            loop {
                let mut message = Vec::new();
                let read = stdout.read_until(0, &mut message);
                if read.is_err() || message.pop() != Some(0) || sender.send(message).is_err() {
                    break;
                }
            }
        });
        let mut chromium = Chromium {
            child,
            stdin,
            messages,
            session: None,
            last_id: 0,
            crashed: false,
            limit,
            files: HashMap::new(),
        };
        let target = chromium
            .call(
                "Target.createTarget",
                json!({ "url": "about:blank" }),
                REPLY_TIMEOUT,
            )
            .unwrap();
        let session = chromium
            .call(
                "Target.attachToTarget",
                json!({ "targetId": target["result"]["targetId"], "flatten": true }),
                REPLY_TIMEOUT,
            )
            .unwrap();
        let session = session["result"]["sessionId"].as_str();
        chromium.session = Some(session.expect("the page has a session").to_string());
        let patterns = json!({ "patterns": [{ "urlPattern": format!("{ORIGIN}/*") }] });
        chromium
            .call("Fetch.enable", patterns, REPLY_TIMEOUT)
            .unwrap();
        chromium.files.insert(
            "/".to_string(),
            ServedFile {
                content_type: "text/html",
                body: "<!doctype html>".to_string(),
            },
        );
        chromium.navigate("/");
        chromium
    }

    pub fn serve(&mut self, path: &str, body: &str) {
        let content_type = match path.rsplit_once('.').map(|(_, extension)| extension) {
            Some("js") => "text/javascript",
            Some("css") => "text/css",
            Some("html") => "text/html",
            _ => panic!("the browser serves no content type for {path}"),
        };
        self.files.insert(
            path.to_string(),
            ServedFile {
                content_type,
                body: body.to_string(),
            },
        );
    }

    pub fn navigate(&mut self, path: &str) {
        let reply = self
            .call(
                "Page.navigate",
                json!({ "url": format!("{ORIGIN}{path}") }),
                REPLY_TIMEOUT,
            )
            .unwrap();
        if let Some(error) = reply["result"]["errorText"].as_str() {
            panic!("the browser did not navigate to {path}: {error}");
        }
        self.evaluate::<()>(
            "new Promise((resolve) => document.readyState === 'complete' \
               ? resolve() : addEventListener('load', () => resolve()))",
        )
        .unwrap_or_else(|error| panic!("the document at {path} did not load: {error}"));
    }

    pub fn evaluate<T: DeserializeOwned>(&mut self, expression: &str) -> Result<T, String> {
        self.evaluate_in_time(expression).unwrap_or_else(|| {
            panic!(
                "the browser stopped the expression, which ran longer than {} ms",
                self.limit.as_millis()
            )
        })
    }

    pub fn evaluate_in_time<T: DeserializeOwned>(
        &mut self,
        expression: &str,
    ) -> Option<Result<T, String>> {
        let started = Instant::now();
        let reply = self.call(
            "Runtime.evaluate",
            json!({
                "expression": expression,
                "returnByValue": true,
                "awaitPromise": true,
                "timeout": self.limit.as_millis() as u64,
            }),
            self.limit + LIMIT_MARGIN,
        );
        let reply = match reply {
            Ok(reply) if reply["error"].is_null() => reply,
            Ok(_) if started.elapsed() >= self.limit => return None,
            Err(error) if self.crashed => panic!("{error}"),
            failed => panic!(
                "the browser did not evaluate the expression, as when it runs longer than \
                 {} ms: {}",
                self.limit.as_millis(),
                failed.map_or_else(|error| error, |reply| reply["error"].to_string())
            ),
        };
        let exception = &reply["result"]["exceptionDetails"];
        if !exception.is_null() {
            let thrown = exception["exception"]["description"]
                .as_str()
                .or(exception["text"].as_str())
                .unwrap_or("the expression threw");
            return Some(Err(thrown.to_string()));
        }
        let value = &reply["result"]["result"]["value"];
        Some(Ok(T::deserialize(value).unwrap_or_else(|error| {
            panic!(
                "the expression gave {value}, which does not deserialize as {}: {error}",
                std::any::type_name::<T>()
            )
        })))
    }

    pub fn collect_garbage(&mut self) {
        self.call("HeapProfiler.collectGarbage", json!({}), REPLY_TIMEOUT)
            .unwrap();
    }

    fn call(&mut self, method: &str, params: Value, wait: Duration) -> Result<Value, String> {
        if self.crashed {
            return Err("the page has crashed".to_string());
        }
        let id = self.send(method, params);
        let mut events = Vec::new();
        loop {
            let reply = match self.messages.recv_timeout(wait) {
                Ok(reply) => reply,
                Err(RecvTimeoutError::Timeout) => {
                    return Err(format!(
                        "the browser sent no reply to {method} within {} ms, but the \
                         events {events:?}",
                        wait.as_millis()
                    ));
                }
                Err(RecvTimeoutError::Disconnected) => {
                    panic!("the browser did not start or has stopped: is `chromium` installed?")
                }
            };
            let reply: Value = serde_json::from_slice(&reply).expect("a reply is JSON");
            if reply["id"] == id {
                return Ok(reply);
            }
            let Some(event) = reply["method"].as_str() else {
                continue;
            };
            if event == "Inspector.targetCrashed" {
                self.crashed = true;
                return Err("the page crashed, as when it runs out of memory".to_string());
            }
            if event == "Fetch.requestPaused" {
                self.fulfill(&reply["params"]);
            }
            events.push(event.to_string());
        }
    }

    fn fulfill(&mut self, paused: &Value) {
        let url = paused["request"]["url"].as_str().unwrap_or_default();
        let path = url.strip_prefix(ORIGIN).unwrap_or_default();
        let path = path.split_once('?').map_or(path, |(path, _)| path);
        let (code, content_type, body) = match self.files.get(path) {
            Some(file) => (200, file.content_type, file.body.as_bytes()),
            None => (404, "text/plain", &b""[..]),
        };
        let mut encoded = String::with_capacity(body.len().div_ceil(3) * 4);
        for chunk in body.chunks(3) {
            let bits = chunk.iter().enumerate().fold(0u32, |bits, (i, byte)| {
                bits | u32::from(*byte) << (16 - 8 * i)
            });
            for i in 0..4 {
                encoded.push(match i <= chunk.len() {
                    true => BASE64[(bits >> (18 - 6 * i) & 63) as usize] as char,
                    false => '=',
                });
            }
        }
        self.send(
            "Fetch.fulfillRequest",
            json!({
                "requestId": paused["requestId"],
                "responseCode": code,
                "responseHeaders": [
                    { "name": "Content-Type", "value": content_type },
                    { "name": "Access-Control-Allow-Origin", "value": "*" },
                ],
                "body": encoded,
            }),
        );
    }

    fn send(&mut self, method: &str, params: Value) -> u64 {
        self.last_id += 1;
        let mut message = json!({ "id": self.last_id, "method": method, "params": params });
        if let Some(session) = &self.session {
            message["sessionId"] = json!(session);
        }
        let mut bytes = message.to_string().into_bytes();
        bytes.push(0);
        // A browser that is gone fails the wait for a reply.
        let _ = self.stdin.as_mut().unwrap().write_all(&bytes);
        self.last_id
    }
}

impl Drop for Chromium {
    fn drop(&mut self) {
        self.stdin.take();
        let _ = self.child.wait();
    }
}

#[cfg(test)]
mod tests {
    use std::panic::{AssertUnwindSafe, catch_unwind};

    use super::*;

    const LIMIT: Duration = Duration::from_secs(2);

    #[test]
    #[ignore = "needs chromium"]
    fn should_evaluate_expressions_in_one_page() {
        let mut chromium = Chromium::start(LIMIT);
        assert_eq!(chromium.evaluate("document.body.append('A')"), Ok(()));
        assert_eq!(
            chromium.evaluate("document.body.textContent + 'B'"),
            Ok("AB".to_string())
        );
        assert_eq!(chromium.evaluate("[1, 'A']"), Ok((1, "A".to_string())));
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_give_the_value_of_a_promise_once_it_settles() {
        let mut chromium = Chromium::start(LIMIT);
        assert_eq!(
            chromium.evaluate("new Promise((resolve) => setTimeout(() => resolve('A')))"),
            Ok("A".to_string())
        );
        let error = chromium
            .evaluate::<()>("Promise.reject(new TypeError('B'))")
            .unwrap_err();
        assert!(error.starts_with("TypeError: B"), "{error}");
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_fail_when_the_value_is_not_of_the_type_asked_for() {
        let mut chromium = Chromium::start(LIMIT);
        let evaluated = catch_unwind(AssertUnwindSafe(|| chromium.evaluate::<String>("1")));
        let panic = evaluated.unwrap_err();
        let message = panic.downcast_ref::<String>().unwrap();
        assert!(
            message.starts_with(
                "the expression gave 1, which does not deserialize as alloc::string::String"
            ),
            "{message}"
        );
        assert_eq!(chromium.evaluate("'A'"), Ok("A".to_string()));
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_import_modules_from_blob_urls() {
        let mut chromium = Chromium::start(LIMIT);
        let imported = chromium.evaluate(
            "(async () => {
              const blob = (js) => URL.createObjectURL(new Blob([js], { type: 'text/javascript' }));
              const a = blob('export const a = 1;');
              const b = blob(`import { a } from ${JSON.stringify(a)}; export const b = a + 1;`);
              return (await import(b)).b;
            })()",
        );
        assert_eq!(imported, Ok(2));
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_serve_modules_that_import_each_other() {
        let mut chromium = Chromium::start(LIMIT);
        chromium.serve("/a.js", "export const a = 'å';");
        chromium.serve(
            "/b.js",
            "import { a } from './a.js'; export const b = a + 'B';",
        );
        let imported = chromium.evaluate("import('/b.js').then((m) => m.b)");
        assert_eq!(imported, Ok("åB".to_string()));
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_serve_a_new_module_for_each_query_of_a_path() {
        let mut chromium = Chromium::start(LIMIT);
        chromium.serve("/a.js", "export const a = {};");
        chromium.serve("/b.js", "export { a } from './a.js'; export const b = {};");
        let imported = chromium.evaluate(
            "Promise.all([import('/b.js?1'), import('/b.js?2')])
              .then(([one, two]) => [one.a === two.a, one.b === two.b])",
        );
        assert_eq!(imported, Ok((true, false)));
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_navigate_to_a_document_it_serves() {
        let mut chromium = Chromium::start(LIMIT);
        chromium.serve("/a.html", "<!doctype html><p>A</p>");
        chromium.serve("/b.js", "export const b = 'B';");
        chromium.navigate("/a.html");
        assert_eq!(
            chromium.evaluate(
                "import('./b.js').then((m) => [location.href, document.body.textContent + m.b])"
            ),
            Ok((format!("{ORIGIN}/a.html"), "AB".to_string()))
        );
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_fail_to_import_a_module_it_does_not_serve() {
        let mut chromium = Chromium::start(LIMIT);
        let error = chromium.evaluate::<()>("import('/a.js')").unwrap_err();
        assert!(error.starts_with("TypeError"), "{error}");
        assert_eq!(chromium.evaluate("'A'"), Ok("A".to_string()));
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_give_what_an_expression_throws() {
        let mut chromium = Chromium::start(LIMIT);
        let error = chromium.evaluate::<()>("null.a").unwrap_err();
        assert!(error.starts_with("TypeError"), "{error}");
        assert_eq!(chromium.evaluate("'A'"), Ok("A".to_string()));
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_collect_the_garbage_of_the_page() {
        let mut chromium = Chromium::start(LIMIT);
        assert_eq!(
            chromium.evaluate("globalThis.a = new WeakRef({}); typeof a.deref()"),
            Ok("object".to_string())
        );
        chromium.collect_garbage();
        assert_eq!(
            chromium.evaluate("typeof a.deref()"),
            Ok("undefined".to_string())
        );
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_fail_at_once_when_the_page_has_crashed() {
        let mut chromium = Chromium::start(LIMIT);
        let started = std::time::Instant::now();
        let crash = chromium.call("Page.crash", json!({}), REPLY_TIMEOUT);
        assert_eq!(
            crash,
            Err("the page crashed, as when it runs out of memory".to_string())
        );
        let evaluated = catch_unwind(AssertUnwindSafe(|| chromium.evaluate::<String>("'A'")));
        let panic = evaluated.unwrap_err();
        assert_eq!(
            panic.downcast_ref::<String>().map(String::as_str),
            Some("the page has crashed")
        );
        assert!(started.elapsed() < REPLY_TIMEOUT);
    }

    #[test]
    #[ignore = "needs chromium"]
    fn should_stop_an_expression_that_runs_longer_than_the_limit() {
        let mut chromium = Chromium::start(Duration::from_millis(200));
        for (expression, expected) in [
            (
                "while (true) {}",
                "the browser stopped the expression, which ran longer than 200 ms",
            ),
            (
                "(async () => { await null; while (true) {} })()",
                "the browser did not evaluate the expression, as when it runs longer than 200 ms",
            ),
        ] {
            let evaluated = catch_unwind(AssertUnwindSafe(|| chromium.evaluate::<()>(expression)));
            let panic = evaluated.unwrap_err();
            let message = panic.downcast_ref::<String>().unwrap();
            assert!(message.starts_with(expected), "{message}");
            assert_eq!(chromium.evaluate("'A'"), Ok("A".to_string()));
        }
    }
}
