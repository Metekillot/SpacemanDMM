//! Exact source ranges of parser annotations and `ProcValue::body_range`,
//! including the `VariableValue` and `ProcDefinition` annotations the language
//! server slices to return the source text of var values and proc definitions.
//!
//! The intended behavior is that a range covers exactly the source text of
//! the construct it describes: no trailing whitespace, no trailing comment,
//! no following newline, and never a location in another file.
//!
//! Annotation ranges are stored inclusive (`AnnotationTree::insert` stores
//! `start..end` as `[start, end.pred()]`); `body_range` is a half-open
//! `Range<Location>`. Locations are 1-based, with a tab counting as one column.
//!
//! Tests marked "guard" passed before token ends were tracked and pin down
//! behavior that must not change.
//!
//! Tokens produced by a macro expansion have no source text of their own, so
//! each covers the whole invocation, arguments included.
//!
//! Not covered here: `ProcBody`, `TreeBlock`, `LocalVarScope` and
//! `ProcArgument`, which deliberately extend to the start of the next token
//! because the language server uses them as regions containing the cursor.
//! `ProcArguments` intentionally stops before the closing parenthesis
//! (`parser.rs`, "location of the closing parenthesis").

extern crate dreammaker as dm;

use dm::Location;
use dm::annotation::{Annotation, AnnotationTree};
use dm::objtree::ObjectTree;

struct Parsed {
    src: String,
    annotations: AnnotationTree,
    tree: ObjectTree,
}

/// Parse `src` the way dm-langserver does in single-file mode: preprocessor
/// annotations enabled, parser annotating while building the object tree.
fn parse(src: &str) -> Parsed {
    let context = dm::Context::default();
    let mut pp = dm::Preprocessor::from_buffer(&context, "test.dm".into(), src.to_owned());
    pp.enable_annotations();
    let mut annotations = AnnotationTree::default();
    let tree = {
        let indent = dm::IndentProcessor::new(&context, &mut pp);
        let mut parser = dm::Parser::new(&context, indent);
        parser.enable_procs();
        parser.annotate_to(&mut annotations);
        parser.parse_object_tree()
    };
    annotations.merge(pp.take_annotations().unwrap());
    Parsed {
        src: src.to_owned(),
        annotations,
        tree,
    }
}

/// Byte offset of a 1-based `(line, column)` in `src`. Column 0 is the newline
/// that ends the previous line, which is what an inclusive end produced by
/// `pred()` from column 1 refers to.
fn offset(src: &str, loc: Location) -> usize {
    let mut line_start = 0;
    for _ in 1..loc.line {
        line_start += src[line_start..]
            .find('\n')
            .unwrap_or_else(|| panic!("{loc:?} is past the end of the source"))
            + 1;
    }
    (line_start + loc.column as usize)
        .checked_sub(1)
        .unwrap_or_else(|| panic!("{loc:?} is before the start of the source"))
}

/// The source text covered by an inclusive `[start, end]` range.
fn covered_inclusive(src: &str, start: Location, end: Location) -> &str {
    &src[offset(src, start)..=offset(src, end)]
}

/// The source text covered by a half-open `start..end` range.
fn covered_exclusive(src: &str, start: Location, end: Location) -> &str {
    &src[offset(src, start)..offset(src, end)]
}

/// Assert that exactly one annotation matching `pred` starts on `start.0`,
/// that it starts at `start`, and that it covers exactly `expected`.
fn assert_covers(
    p: &Parsed,
    what: &str,
    pred: impl Fn(&Annotation) -> bool,
    start: (u32, u16),
    expected: &str,
) {
    let matches: Vec<(Location, Location)> = p
        .annotations
        .iter()
        .filter(|(r, a)| r.start.line == start.0 && pred(a))
        .map(|(r, _)| (r.start, r.end))
        .collect();
    assert_eq!(
        matches.len(),
        1,
        "{what}: expected one matching annotation on line {}, found {matches:?}",
        start.0
    );
    let (s, e) = matches[0];
    assert_eq!((s.line, s.column), start, "{what}: wrong start");
    let got = covered_inclusive(&p.src, s, e);
    assert_eq!(
        got, expected,
        "{what}: annotation {}:{}..={}:{} covers {got:?}, expected {expected:?}",
        s.line, s.column, e.line, e.column
    );
}

fn is_unscoped_var(name: &str) -> impl Fn(&Annotation) -> bool + '_ {
    move |a| matches!(a, Annotation::UnscopedVar(ident) if ident.as_str() == name)
}

fn is_tree_path<'a>(idents: &'a [&'a str]) -> impl Fn(&Annotation) -> bool + 'a {
    move |a| {
        matches!(a, Annotation::TreePath(_, got)
            if got.iter().map(|i| i.as_str()).eq(idents.iter().copied()))
    }
}

/// The `body_range` of the only definition of the global proc `name`.
fn body_range(tree: &ObjectTree, name: &str) -> std::ops::Range<Location> {
    let proc = tree
        .root()
        .get()
        .procs
        .get(name)
        .unwrap_or_else(|| panic!("no global proc {name:?}"));
    assert_eq!(proc.value.len(), 1, "expected one definition of {name:?}");
    proc.value[0]
        .body_range
        .clone()
        .unwrap_or_else(|| panic!("{name:?} has no body_range"))
}

// ----------------------------------------------------------------------------
// Token annotations

#[test]
fn unscoped_var_before_operator() {
    let p = parse("/proc/test(x)\n\tif (x > 1)\n\t\treturn\n");
    assert_covers(&p, "UnscopedVar x", is_unscoped_var("x"), (2, 6), "x");
}

#[test]
fn unscoped_var_at_end_of_line() {
    let p = parse("/proc/test(x, i)\n\tx += i\n");
    assert_covers(&p, "UnscopedVar i", is_unscoped_var("i"), (2, 7), "i");
}

#[test]
fn unscoped_var_before_punctuation() {
    // guard
    let p = parse("/proc/test(x)\n\treturn x.y\n");
    assert_covers(&p, "UnscopedVar x", is_unscoped_var("x"), (2, 9), "x");
}

#[test]
fn scoped_var_before_operator() {
    let p = parse("/proc/test(x)\n\treturn x.y + 1\n");
    let is_scoped_y =
        |a: &Annotation| matches!(a, Annotation::ScopedVar(_, ident) if ident.as_str() == "y");
    assert_covers(&p, "ScopedVar y", is_scoped_y, (2, 11), "y");
}

#[test]
fn unscoped_call_name() {
    // guard
    let p = parse("/proc/test()\n\tfoo(1)\n");
    let is_call =
        |a: &Annotation| matches!(a, Annotation::UnscopedCall(ident) if ident.as_str() == "foo");
    assert_covers(&p, "UnscopedCall foo", is_call, (2, 2), "foo");
}

#[test]
fn scoped_call_name() {
    // guard
    let p = parse("/proc/test(x)\n\tx.bar(2)\n");
    let is_call =
        |a: &Annotation| matches!(a, Annotation::ScopedCall(_, ident) if ident.as_str() == "bar");
    assert_covers(&p, "ScopedCall bar", is_call, (2, 4), "bar");
}

#[test]
fn var_tree_path_before_assignment() {
    let p = parse("/obj/foo\n\tvar/a = 1\n");
    assert_covers(
        &p,
        "TreePath var/a",
        is_tree_path(&["var", "a"]),
        (2, 2),
        "var/a",
    );
}

#[test]
fn var_path_segment_before_assignment() {
    let p = parse("/obj/foo\n\tvar/a = 1\n");
    let is_second_segment = |a: &Annotation| matches!(a, Annotation::InSequence(1));
    assert_covers(&p, "InSequence 1 (a)", is_second_segment, (2, 6), "a");
}

#[test]
fn variable_definition_followed_by_another() {
    // guard
    let p = parse("/obj/foo\n\tvar/a = 1 + 2\n\tvar/b = 3\n");
    let is_a = |a: &Annotation| matches!(a, Annotation::Variable(idents) if idents.last().is_some_and(|i| i.as_str() == "a"));
    assert_covers(&p, "Variable a", is_a, (2, 2), "var/a = 1 + 2");
}

#[test]
fn variable_definition_at_end_of_block() {
    let p = parse("/obj/foo\n\tvar/a = 1 + 2\n");
    let is_variable = |a: &Annotation| matches!(a, Annotation::Variable(..));
    assert_covers(&p, "Variable a", is_variable, (2, 2), "var/a = 1 + 2");
}

#[test]
fn variable_definition_before_trailing_comment() {
    let p = parse("/obj/foo\n\tvar/b = 3 // note\n");
    let is_variable = |a: &Annotation| matches!(a, Annotation::Variable(..));
    assert_covers(&p, "Variable b", is_variable, (2, 2), "var/b = 3");
}

#[test]
fn proc_parameter_before_default() {
    let p = parse("/proc/test(x = 5)\n\treturn x\n");
    assert_covers(
        &p,
        "parameter TreePath x",
        is_tree_path(&["x"]),
        (1, 12),
        "x",
    );
}

#[test]
fn proc_header() {
    // guard
    let p = parse("/proc/test(x = 5, y as num)\n\treturn x\n");
    let is_header = |a: &Annotation| matches!(a, Annotation::ProcHeader(..));
    assert_covers(
        &p,
        "ProcHeader test",
        is_header,
        (1, 1),
        "/proc/test(x = 5, y as num)",
    );
}

#[test]
fn missing_ident_is_a_point_after_the_dot() {
    // guard: point annotations are inserted as `x..x`, stored as
    // `[x, x.pred()]`, and match only a cursor exactly at `x`.
    let p = parse("/proc/test(x)\n\treturn x.\n");
    let points: Vec<(Location, Location)> = p
        .annotations
        .iter()
        .filter(|(_, a)| matches!(a, Annotation::ScopedMissingIdent(..)))
        .map(|(r, _)| (r.start, r.end))
        .collect();
    assert_eq!(points.len(), 1, "found {points:?}");
    let (start, end) = points[0];
    assert_eq!(
        (start.line, start.column),
        (2, 11),
        "point should sit just after the `.`"
    );
    assert_eq!(end, start.pred(), "point annotation should be zero-width");
}

// ----------------------------------------------------------------------------
// ProcValue::body_range

#[test]
fn body_range_excludes_following_blank_lines_and_definitions() {
    let p = parse("/proc/first()\n\treturn 1\n\n/proc/second()\n\treturn 2\n");
    let r = body_range(&p.tree, "first");
    assert_eq!(
        covered_exclusive(&p.src, r.start, r.end),
        "return 1",
        "body_range {:?}..{:?}",
        r.start,
        r.end
    );
}

#[test]
fn body_range_covers_all_statements() {
    let p = parse("/proc/test(x)\n\tif (x)\n\t\treturn 1\n\tx += 2\n");
    let r = body_range(&p.tree, "test");
    assert_eq!(
        covered_exclusive(&p.src, r.start, r.end),
        "if (x)\n\t\treturn 1\n\tx += 2",
        "body_range {:?}..{:?}",
        r.start,
        r.end
    );
}

#[test]
fn body_range_stays_in_file_of_proc_that_ends_an_include() {
    let dir = std::env::temp_dir().join(format!("dm_body_range_test_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let included = "/proc/last()\n\treturn 1\n";
    std::fs::write(dir.join("last.dm"), included).unwrap();
    std::fs::write(dir.join("test.dme"), "#include \"last.dm\"\n").unwrap();

    let context = dm::Context::default();
    let pp = dm::Preprocessor::new(&context, dir.join("test.dme")).unwrap();
    let tree = {
        let indent = dm::IndentProcessor::new(&context, pp);
        let mut parser = dm::Parser::new(&context, indent);
        parser.enable_procs();
        parser.parse_object_tree()
    };
    let _ = std::fs::remove_dir_all(&dir);

    let proc_file = tree.root().get().procs["last"].value[0].location.file;
    let r = body_range(&tree, "last");
    assert_eq!(
        r.start.file, proc_file,
        "body_range starts outside the proc's file: {r:?}"
    );
    assert_eq!(
        r.end.file, proc_file,
        "body_range ends outside the proc's file: {r:?}"
    );
    assert_eq!(
        covered_exclusive(included, r.start, r.end),
        "return 1",
        "body_range {r:?}"
    );
}

#[test]
fn variable_definition_with_string_value() {
    let p = parse("/obj/foo\n\tvar/s = \"hi\"\n");
    let is_variable = |a: &Annotation| matches!(a, Annotation::Variable(..));
    assert_covers(&p, "Variable s", is_variable, (2, 2), "var/s = \"hi\"");
}

#[test]
fn resource_literal() {
    let p = parse("/obj/foo\n\ticon = 'icon.dmi'\n");
    let is_resource = |a: &Annotation| matches!(a, Annotation::Resource(..));
    assert_covers(&p, "Resource", is_resource, (2, 9), "'icon.dmi'");
}

#[test]
fn variable_definition_at_end_of_file_without_newline() {
    let p = parse("/obj/foo\n\tvar/a = 10");
    let is_variable = |a: &Annotation| matches!(a, Annotation::Variable(..));
    assert_covers(&p, "Variable a", is_variable, (2, 2), "var/a = 10");
}

// ----------------------------------------------------------------------------
// Macro expansions: every expanded token covers the whole invocation.

#[test]
fn variable_definition_with_constant_macro() {
    let p = parse("#define FOO 5\n/obj/foo\n\tvar/a = FOO\n");
    let is_variable = |a: &Annotation| matches!(a, Annotation::Variable(..));
    assert_covers(&p, "Variable a", is_variable, (3, 2), "var/a = FOO");
}

#[test]
fn variable_definition_with_function_macro() {
    let p = parse("#define ADD(x, y) (x + y)\n/obj/foo\n\tvar/a = ADD(1, 2)\n");
    let is_variable = |a: &Annotation| matches!(a, Annotation::Variable(..));
    assert_covers(&p, "Variable a", is_variable, (3, 2), "var/a = ADD(1, 2)");
}

// ----------------------------------------------------------------------------
// body_range for other body forms

#[test]
fn body_range_of_brace_body() {
    let p = parse("/proc/test() {\n\treturn 1\n}\n");
    let r = body_range(&p.tree, "test");
    assert_eq!(
        covered_exclusive(&p.src, r.start, r.end),
        "return 1",
        "body_range {r:?}"
    );
}

#[test]
fn body_range_of_same_line_body() {
    let p = parse("/proc/test() return 1\n/proc/other()\n\treturn 2\n");
    let r = body_range(&p.tree, "test");
    assert_eq!(
        covered_exclusive(&p.src, r.start, r.end),
        "return 1",
        "body_range {r:?}"
    );
}

#[test]
fn body_range_of_empty_body_is_none() {
    let p = parse("/proc/test();\n/proc/other()\n\treturn 2\n");
    let proc = &p.tree.root().get().procs["test"].value[0];
    assert_eq!(
        proc.body_range, None,
        "a proc without a body has no body_range"
    );
}

// ----------------------------------------------------------------------------
// ProcDefinition: the exact source text of a whole proc definition

fn is_proc_definition(a: &Annotation) -> bool {
    matches!(a, Annotation::ProcDefinition(..))
}

#[test]
fn proc_definition_of_indented_body() {
    let p = parse("/proc/first()\n\treturn 1\n\n/proc/second()\n\treturn 2\n");
    assert_covers(
        &p,
        "ProcDefinition first",
        is_proc_definition,
        (1, 1),
        "/proc/first()\n\treturn 1",
    );
}

#[test]
fn proc_definition_covers_all_statements() {
    let p = parse("/proc/test(x)\n\tif (x)\n\t\treturn 1\n\tx += 2\n");
    assert_covers(
        &p,
        "ProcDefinition test",
        is_proc_definition,
        (1, 1),
        "/proc/test(x)\n\tif (x)\n\t\treturn 1\n\tx += 2",
    );
}

#[test]
fn proc_definition_excludes_trailing_comments() {
    let p = parse("/proc/test()\n\treturn 1 // done\n// about next\n/proc/next()\n\treturn 2\n");
    assert_covers(
        &p,
        "ProcDefinition test",
        is_proc_definition,
        (1, 1),
        "/proc/test()\n\treturn 1",
    );
}

#[test]
fn proc_definition_of_brace_body_includes_braces() {
    let p = parse("/proc/test() {\n\treturn 1\n}\n");
    assert_covers(
        &p,
        "ProcDefinition test",
        is_proc_definition,
        (1, 1),
        "/proc/test() {\n\treturn 1\n}",
    );
}

#[test]
fn proc_definition_of_same_line_body() {
    let p = parse("/proc/test() return 1\n/proc/other()\n\treturn 2\n");
    assert_covers(
        &p,
        "ProcDefinition test",
        is_proc_definition,
        (1, 1),
        "/proc/test() return 1",
    );
}

#[test]
fn proc_definition_without_body() {
    let p = parse("/proc/test();\n/proc/other()\n\treturn 2\n");
    assert_covers(
        &p,
        "ProcDefinition test",
        is_proc_definition,
        (1, 1),
        "/proc/test();",
    );
}

#[test]
fn proc_definition_under_a_type() {
    let p = parse("/obj/foo\n\tproc/bar(x)\n\t\treturn x + 1\n");
    assert_covers(
        &p,
        "ProcDefinition bar",
        is_proc_definition,
        (2, 2),
        "proc/bar(x)\n\t\treturn x + 1",
    );
}

#[test]
fn proc_definition_stays_in_file_of_proc_that_ends_an_include() {
    let dir = std::env::temp_dir().join(format!("dm_proc_definition_test_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let included = "/proc/last()\n\treturn 1\n";
    std::fs::write(dir.join("last.dm"), included).unwrap();
    std::fs::write(dir.join("test.dme"), "#include \"last.dm\"\n").unwrap();

    let context = dm::Context::default();
    let pp = dm::Preprocessor::new(&context, dir.join("test.dme")).unwrap();
    let mut annotations = AnnotationTree::default();
    let tree = {
        let indent = dm::IndentProcessor::new(&context, pp);
        let mut parser = dm::Parser::new(&context, indent);
        parser.enable_procs();
        parser.annotate_to(&mut annotations);
        parser.parse_object_tree()
    };
    let _ = std::fs::remove_dir_all(&dir);

    let proc_file = tree.root().get().procs["last"].value[0].location.file;
    let found: Vec<_> = annotations
        .iter()
        .filter(|(_, a)| is_proc_definition(a))
        .map(|(r, _)| (r.start, r.end))
        .collect();
    assert_eq!(found.len(), 1, "found {found:?}");
    let (start, end) = found[0];
    assert_eq!(
        start.file, proc_file,
        "ProcDefinition starts outside the proc's file: {found:?}"
    );
    assert_eq!(
        end.file, proc_file,
        "ProcDefinition ends outside the proc's file: {found:?}"
    );
    assert_eq!(
        covered_inclusive(included, start, end),
        "/proc/last()\n\treturn 1"
    );
}

// ----------------------------------------------------------------------------
// VariableValue: the exact source text of an assigned value

fn is_variable_value(a: &Annotation) -> bool {
    matches!(a, Annotation::VariableValue(..))
}

#[test]
fn variable_value_is_only_the_value() {
    let p = parse("/obj/foo\n\tvar/obj/item/wear_suit = null\n");
    assert_covers(
        &p,
        "VariableValue wear_suit",
        is_variable_value,
        (2, 27),
        "null",
    );
}

#[test]
fn variable_value_excludes_input_specifier_and_comment() {
    let p = parse("/obj/foo\n\tvar/x = 5 as num // five\n");
    assert_covers(&p, "VariableValue x", is_variable_value, (2, 10), "5");
}

#[test]
fn variable_value_spanning_lines() {
    let p = parse("/obj/foo\n\tvar/list/l = list(\n\t\t1,\n\t\t2,\n\t)\n");
    assert_covers(
        &p,
        "VariableValue l",
        is_variable_value,
        (2, 15),
        "list(\n\t\t1,\n\t\t2,\n\t)",
    );
}

#[test]
fn variable_value_of_an_override() {
    let p = parse("/obj/foo\n\tvar/a = 1\n/obj/foo/bar\n\ta = FOO\n");
    assert_covers(
        &p,
        "VariableValue a (override)",
        is_variable_value,
        (4, 6),
        "FOO",
    );
}

#[test]
fn variable_value_with_string() {
    let p = parse("/obj/foo\n\tvar/s = \"hi\"\n");
    assert_covers(&p, "VariableValue s", is_variable_value, (2, 10), "\"hi\"");
}

#[test]
fn variable_value_at_end_of_file_without_newline() {
    let p = parse("/obj/foo\n\tvar/a = 10");
    assert_covers(&p, "VariableValue a", is_variable_value, (2, 10), "10");
}

#[test]
fn variable_without_value_has_no_value_annotation() {
    let p = parse("/obj/foo\n\tvar/a\n");
    assert!(
        !p.annotations.iter().any(|(_, a)| is_variable_value(a)),
        "a declaration without a value should have no VariableValue"
    );
}

// ----------------------------------------------------------------------------
// Macro expansions: every expanded token covers the whole invocation.

#[test]
fn variable_value_with_constant_macro() {
    let p = parse("#define FOO 5\n/obj/foo\n\tvar/a = FOO\n");
    assert_covers(&p, "VariableValue a", is_variable_value, (3, 10), "FOO");
}

#[test]
fn variable_value_with_function_macro() {
    let p = parse("#define ADD(x, y) (x + y)\n/obj/foo\n\tvar/a = ADD(1, 2)\n");
    assert_covers(
        &p,
        "VariableValue a",
        is_variable_value,
        (3, 10),
        "ADD(1, 2)",
    );
}

#[test]
fn variable_value_with_function_macro_name_not_called() {
    // A function-like macro's name not followed by `(` is passed through, and
    // so is the token after it, each with its own source span.
    let p = parse("#define F(x) x\n/obj/foo\n\tvar/a = F + 1\n");
    assert_covers(&p, "VariableValue a", is_variable_value, (3, 10), "F + 1");
}

#[test]
fn proc_definition_ending_in_macro() {
    let p = parse("#define DONE return 1\n/proc/test()\n\tDONE\n/proc/other()\n\treturn 2\n");
    assert_covers(
        &p,
        "ProcDefinition test",
        is_proc_definition,
        (2, 1),
        "/proc/test()\n\tDONE",
    );
}
