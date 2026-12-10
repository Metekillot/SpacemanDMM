//! LSP ranges reported for annotations by `experimental/dreammaker/queryAnnotation`.
//!
//! LSP `Range.end` is exclusive. The annotation tree stores ranges inclusive
//! (`[start, end.pred()]`), so the server must convert the stored end back to
//! an exclusive position when it reports a range.
//!
//! These tests use tokens whose parser ranges are already exact (a token
//! immediately followed by punctuation), so they isolate the server's
//! conversion from the parser's trailing-whitespace problem, which is covered
//! by `dreammaker/tests/annotation_range_tests.rs`.

use std::io::{BufRead, BufReader, Read, Write};
use std::path::PathBuf;
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};

use serde_json::{Value, json};

/// A dm-langserver process with a workspace containing one `.dme`.
struct Server {
    child: Child,
    stdin: ChildStdin,
    stdout: BufReader<ChildStdout>,
    next_id: u64,
    dir: PathBuf,
    dme_url: String,
}

impl Server {
    fn start(test_name: &str, dme_source: &str) -> Server {
        let dir =
            std::env::temp_dir().join(format!("dm_langserver_{test_name}_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let dme = dir.join("test.dme");
        std::fs::write(&dme, dme_source).unwrap();

        let mut child = Command::new(env!("CARGO_BIN_EXE_dm-langserver"))
            .current_dir(&dir)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("failed to start dm-langserver");
        let stdin = child.stdin.take().unwrap();
        let stdout = BufReader::new(child.stdout.take().unwrap());
        let mut server = Server {
            child,
            stdin,
            stdout,
            next_id: 1,
            dme_url: url::Url::from_file_path(&dme).unwrap().to_string(),
            dir,
        };

        let root = url::Url::from_directory_path(&server.dir)
            .unwrap()
            .to_string();
        server.request(
            "initialize",
            json!({ "processId": null, "rootUri": root, "capabilities": {} }),
        );
        // Parses the environment before the server reads the next message.
        server.notify("initialized", json!({}));
        server
    }

    fn send(&mut self, message: Value) {
        let body = serde_json::to_vec(&message).unwrap();
        write!(self.stdin, "Content-Length: {}\r\n\r\n", body.len()).unwrap();
        self.stdin.write_all(&body).unwrap();
        self.stdin.flush().unwrap();
    }

    fn receive(&mut self) -> Value {
        let mut length = None;
        loop {
            let mut line = String::new();
            assert!(
                self.stdout.read_line(&mut line).unwrap() > 0,
                "dm-langserver closed its output"
            );
            let line = line.trim_end();
            if line.is_empty() {
                break;
            }
            if let Some((name, value)) = line.split_once(':')
                && name.eq_ignore_ascii_case("content-length")
            {
                length = Some(value.trim().parse::<usize>().unwrap());
            }
        }
        let mut body = vec![0; length.expect("message without Content-Length")];
        self.stdout.read_exact(&mut body).unwrap();
        serde_json::from_slice(&body).unwrap()
    }

    fn notify(&mut self, method: &str, params: Value) {
        self.send(json!({ "jsonrpc": "2.0", "method": method, "params": params }));
    }

    /// Send a request and return its `result`, skipping server notifications.
    fn request(&mut self, method: &str, params: Value) -> Value {
        let id = self.next_id;
        self.next_id += 1;
        self.send(json!({ "jsonrpc": "2.0", "id": id, "method": method, "params": params }));
        loop {
            let message = self.receive();
            if message.get("method").is_none() && message["id"] == id {
                assert!(message.get("error").is_none(), "{method} failed: {message}");
                return message["result"].clone();
            }
        }
    }

    /// Annotations of the `.dme` at a 0-based LSP position.
    fn annotations_at(&mut self, line: u32, character: u32) -> Vec<Value> {
        let uri = self.dme_url.clone();
        let result = self.request(
            "experimental/dreammaker/queryAnnotation",
            json!({
                "textDocument": { "uri": uri },
                "position": { "line": line, "character": character },
            }),
        );
        result["outputAnnotations"]
            .as_array()
            .expect("no outputAnnotations")
            .clone()
    }
}

impl Drop for Server {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
        let _ = std::fs::remove_dir_all(&self.dir);
    }
}

/// The single annotation of `annotation_type` with `ident`, as its LSP range
/// `((start line, start character), (end line, end character))`.
fn range_of(annotations: &[Value], annotation_type: &str, ident: &str) -> ((u64, u64), (u64, u64)) {
    let found: Vec<&Value> = annotations
        .iter()
        .filter(|a| a["annotation"]["type"] == annotation_type && a["annotation"]["ident"] == ident)
        .collect();
    assert_eq!(
        found.len(),
        1,
        "expected one {annotation_type} {ident:?} in {annotations:#?}"
    );
    let range = &found[0]["range"]["range"];
    let pos = |p: &Value| {
        (
            p["line"].as_u64().unwrap(),
            p["character"].as_u64().unwrap(),
        )
    };
    (pos(&range["start"]), pos(&range["end"]))
}

#[test]
fn single_character_token_has_exclusive_end() {
    // `x` is line 2, column 9 (1-based): LSP line 1, characters [8, 9).
    let mut server = Server::start("single_char", "/proc/test(x)\n\treturn x.y\n");
    let annotations = server.annotations_at(1, 8);
    assert_eq!(
        range_of(&annotations, "UnscopedVar", "x"),
        ((1, 8), (1, 9)),
        "`x` should span one character with an exclusive end"
    );
}

#[test]
fn multi_character_token_has_exclusive_end() {
    // `foo` is line 2, columns 2-4 (1-based): LSP line 1, characters [1, 4).
    let mut server = Server::start("multi_char", "/proc/test()\n\tfoo(1)\n");
    let annotations = server.annotations_at(1, 2);
    assert_eq!(
        range_of(&annotations, "UnscopedCall", "foo"),
        ((1, 1), (1, 4)),
        "`foo` should span three characters with an exclusive end"
    );
}

/// Labels from a `textDocument/completion` request at a 0-based position.
fn completion_labels(server: &mut Server, line: u32, character: u32) -> Vec<String> {
    let uri = server.dme_url.clone();
    let result = server.request(
        "textDocument/completion",
        json!({
            "textDocument": { "uri": uri },
            "position": { "line": line, "character": character },
        }),
    );
    let items = result
        .as_array()
        .or_else(|| result["items"].as_array())
        .cloned()
        .unwrap_or_default();
    items
        .iter()
        .filter_map(|i| i["label"].as_str().map(str::to_owned))
        .collect()
}

#[test]
fn completion_just_after_a_scoped_var_at_end_of_line() {
    // While typing, the cursor sits one column past the identifier. The
    // annotation tree's point query (`[loc.pred(), loc]`) still finds an
    // annotation that ends just before the cursor.
    let src = "/obj/foo\n\tvar/bar = 1\n\tvar/baz = 2\n/proc/test()\n\tvar/obj/foo/f\n\tf.ba\n";
    let mut server = Server::start("completion_eol", src);
    let labels = completion_labels(&mut server, 5, 5);
    assert!(
        labels.iter().any(|l| l == "bar") && labels.iter().any(|l| l == "baz"),
        "expected members of /obj/foo, got {labels:?}"
    );
}

#[test]
fn completion_just_after_a_scoped_var_before_punctuation() {
    let src = "/obj/foo\n\tvar/bar = 1\n\tvar/baz = 2\n/proc/test()\n\tvar/obj/foo/f\n\tworld.log << (f.ba)\n";
    let mut server = Server::start("completion_punct", src);
    let labels = completion_labels(&mut server, 5, 19);
    assert!(
        labels.iter().any(|l| l == "bar") && labels.iter().any(|l| l == "baz"),
        "expected members of /obj/foo, got {labels:?}"
    );
}

// ----------------------------------------------------------------------------
// Positions embedded in serialized ASTs and annotations

/// Every object in `value` that still looks like a raw `dm::Location`.
fn raw_locations(value: &Value, found: &mut Vec<Value>) {
    match value {
        Value::Object(map) => {
            if map.contains_key("file") && map.contains_key("column") {
                found.push(value.clone());
            }
            map.values().for_each(|v| raw_locations(v, found));
        },
        Value::Array(items) => items.iter().for_each(|v| raw_locations(v, found)),
        _ => {},
    }
}

fn query_object_tree(server: &mut Server, path: &str, ast: bool, annotations: bool) -> Value {
    server.request(
        "experimental/dreammaker/objectTree2",
        json!({ "path": path, "include_ast": ast, "include_annotations": annotations }),
    )
}

fn var<'a>(ty: &'a Value, name: &str) -> &'a Value {
    ty["vars"]
        .as_array()
        .and_then(|vars| vars.iter().find(|v| v["name"] == name))
        .unwrap_or_else(|| panic!("no var {name:?} in {ty:#}"))
}

#[test]
fn ast_positions_are_lsp_locations() {
    // `1` is line 2, column 10 (1-based): LSP line 1, character 9.
    let mut server = Server::start("ast_positions", "/obj/foo\n\tvar/a = 1 + 2\n");
    let ty = query_object_tree(&mut server, "/obj/foo", true, false);
    let term = &var(&ty, "a")["expression"]["BinaryOp"]["lhs"]["Base"]["term"];
    assert_eq!(term["elem"], json!({ "Int": 1 }));
    let pos = json!({ "line": 1, "character": 9 });
    assert_eq!(
        term["location"],
        json!({ "uri": server.dme_url, "range": { "start": pos, "end": pos } })
    );
    let mut raw = Vec::new();
    raw_locations(&ty, &mut raw);
    assert!(raw.is_empty(), "unconverted locations: {raw:#?}");
}

#[test]
fn macro_definition_locations_are_lsp_locations() {
    let src = "#define FOO 5\n/obj/foo\n\tvar/a = FOO\n";
    let mut server = Server::start("macro_locations", src);

    let check = |annotations: &[Value], dme_url: &str| {
        let macro_use = annotations
            .iter()
            .map(|a| &a["annotation"])
            .find(|a| a["type"] == "MacroUse")
            .unwrap_or_else(|| panic!("no MacroUse in {annotations:#?}"));
        let def = &macro_use["definition_location"];
        assert_eq!(def["uri"], dme_url, "{def:#}");
        assert_eq!(
            def["range"]["start"]["line"], 0,
            "the #define is on LSP line 0: {def:#}"
        );
    };

    // Through the object tree query...
    let ty = query_object_tree(&mut server, "/obj/foo", false, true);
    let annotations = var(&ty, "a")["annotations"]
        .as_array()
        .cloned()
        .unwrap_or_default();
    check(&annotations, &server.dme_url);
    let mut raw = Vec::new();
    raw_locations(&ty, &mut raw);
    assert!(raw.is_empty(), "unconverted locations: {raw:#?}");

    // ...and through queryAnnotation, on `FOO` (LSP line 2, character 9).
    let dme_url = server.dme_url.clone();
    check(&server.annotations_at(2, 9), &dme_url);
}

// ----------------------------------------------------------------------------
// include_source

#[test]
fn object_tree_source_is_the_text_as_written() {
    let src = "/obj/foo\n\tvar/a = 1 + 2 // sum\n\tvar/b\n\tproc/bar(x)\n\t\treturn x + 1\n\n// next\n/obj/foo/child\n";
    let mut server = Server::start("source", src);
    let ty = server.request(
        "experimental/dreammaker/objectTree2",
        json!({ "path": "/obj/foo", "include_source": true }),
    );
    // A var's source is only the value it assigns.
    assert_eq!(var(&ty, "a")["source"], "1 + 2");
    assert!(
        var(&ty, "b").get("source").is_none(),
        "`var/b` assigns no value: {:#}",
        var(&ty, "b")
    );
    let bar = ty["procs"]
        .as_array()
        .and_then(|p| p.iter().find(|p| p["name"] == "bar"))
        .unwrap_or_else(|| panic!("no proc bar in {ty:#}"));
    assert_eq!(bar["source"], "proc/bar(x)\n\t\treturn x + 1");
    assert!(
        var(&ty, "a").get("annotations").is_none(),
        "annotations were not requested"
    );
}
