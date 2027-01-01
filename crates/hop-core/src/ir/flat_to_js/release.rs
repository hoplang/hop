use std::fmt::Write as _;

use super::{RUNTIME_IMPORT, RUNTIME_MODULES};

const PROBES: [&str; 1] = ["ASSERT"];

const RUNTIME_ENTRY: &str = "runtime.js";

pub const RELEASE_RUNTIME_SPECIFIER: &str = "hop:runtime";

pub fn release_runtime() -> String {
    let modules: Vec<(&str, String)> = RUNTIME_MODULES
        .iter()
        .map(|(name, source)| {
            let mut probed = String::with_capacity(source.len());
            strip_probes(source, &mut probed);
            let mut stripped = String::with_capacity(probed.len());
            strip_comments(&probed, &mut stripped);
            (*name, stripped)
        })
        .collect();
    let source = |name: &str| {
        &modules
            .iter()
            .find(|(module, _)| *module == name)
            .unwrap_or_else(|| panic!("the runtime has no module {name}"))
            .1
    };
    let mut order: Vec<&str> = Vec::new();
    let mut visiting: Vec<&str> = Vec::new();
    let mut pending = vec![(RUNTIME_ENTRY, false)];
    while let Some((name, expanded)) = pending.pop() {
        if order.contains(&name) {
            continue;
        }
        if expanded {
            order.push(name);
            continue;
        }
        assert!(
            !visiting.contains(&name),
            "the runtime module {name} imports itself through its imports"
        );
        visiting.push(name);
        pending.push((name, true));
        pending.extend(
            dependencies(source(name))
                .filter(|dependency| !order.contains(dependency))
                .map(|dependency| (dependency, false)),
        );
    }
    let mut combined = String::new();
    for name in order {
        for line in source(name).lines() {
            if line.starts_with("import ") {
                continue;
            }
            match (name == RUNTIME_ENTRY, line.strip_prefix("export ")) {
                (false, Some(declaration)) => combined.push_str(declaration),
                (true, Some(names)) if names.starts_with('{') => {
                    let (names, _) = names
                        .split_once(" from ")
                        .expect("a re-export names the module it re-exports from");
                    write!(combined, "export {names};").unwrap();
                }
                _ => combined.push_str(line),
            }
            combined.push('\n');
        }
    }
    let mut out = String::new();
    trim_lines(&combined, &mut out);
    out
}

pub fn release_module(source: &str) -> String {
    let mut probed = String::with_capacity(source.len());
    strip_probes(source, &mut probed);
    let mut stripped = String::with_capacity(probed.len());
    strip_comments(&probed, &mut stripped);
    let linked: String = stripped
        .lines()
        .map(|line| match line == RUNTIME_IMPORT {
            true => format!("import * as $ from \"{RELEASE_RUNTIME_SPECIFIER}\";\n"),
            false => format!("{line}\n"),
        })
        .collect();
    let mut out = String::new();
    trim_lines(&linked, &mut out);
    out
}

fn dependencies(source: &str) -> impl Iterator<Item = &str> {
    source
        .lines()
        .filter(|line| line.starts_with("import ") || line.starts_with("export {"))
        .filter_map(|line| line.split_once(" from \"./"))
        .map(|(_, module)| module.trim_end_matches("\";"))
}

fn strip_probes(source: &str, out: &mut String) {
    for line in source.lines() {
        let code = line.trim_start();
        let probe = PROBES.iter().any(|name| {
            code.strip_prefix(name)
                .is_some_and(|rest| rest.starts_with('('))
        });
        let probe_import = code.starts_with("import ") && code.ends_with("from \"./probes.js\";");
        if !probe && !probe_import {
            out.push_str(line);
            out.push('\n');
        }
    }
}

fn trim_lines(source: &str, out: &mut String) {
    for line in source
        .lines()
        .map(str::trim_end)
        .filter(|line| !line.is_empty())
    {
        writeln!(out, "{line}").unwrap();
    }
}

fn strip_comments(source: &str, out: &mut String) {
    let start = out.len();
    let mut indent = true;
    let apart = |c: char| c.is_whitespace() || "()[]{},;:".contains(c);
    let mut chars = source.chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            ' ' if !indent && out.len() > start && out.ends_with(' ') => {}
            ')' | ']' | ',' | ';' => {
                if !indent && out.len() > start && out.ends_with(' ') {
                    out.pop();
                }
                out.push(c);
                indent = false;
            }
            '"' | '\'' => {
                indent = false;
                out.push(c);
                loop {
                    let d = chars.next().expect("a string literal is closed");
                    assert!(d != '\n', "a string literal is closed on its own line");
                    out.push(d);
                    match d {
                        '\\' => out.extend(chars.next()),
                        d if d == c => break,
                        _ => {}
                    }
                }
            }
            '`' => panic!("the release lexer does not know template literals"),
            '/' if chars.peek() == Some(&'/') => while chars.next_if(|&d| d != '\n').is_some() {},
            '/' if chars.peek() == Some(&'*') => {
                chars.next();
                let mut star = false;
                let mut newline = false;
                let mut closed = false;
                for d in chars.by_ref() {
                    if star && d == '/' {
                        closed = true;
                        break;
                    }
                    star = d == '*';
                    newline |= d == '\n';
                }
                assert!(closed, "a block comment is closed");
                if newline {
                    out.push('\n');
                    indent = true;
                } else if out.len() > start
                    && !out.chars().next_back().is_none_or(apart)
                    && !chars.peek().copied().is_none_or(apart)
                {
                    out.push(' ');
                }
            }
            '/' => {
                assert!(
                    out.ends_with(' ') && chars.peek() == Some(&' '),
                    "a slash outside strings and comments is a division with a space on each side, so the release lexer cannot mistake a regex literal for one"
                );
                out.push(c);
                indent = false;
            }
            c => {
                indent = c == '\n' || indent && c == ' ';
                out.push(c);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::flat_program_generator::random_program;
    use crate::ir::flat_to_js::{emit, should_inline};
    use crate::ir::{inline_function_calls, insert_html_markers, optimize_flat};
    use expect_test::expect;
    use indoc::indoc;

    fn strip_comments_string(source: &str) -> String {
        let mut out = String::with_capacity(source.len());
        super::strip_comments(source, &mut out);
        out
    }

    #[test]
    fn fuzz_release_lexer_accepts_emitted_modules() {
        arbtest::arbtest(|u| {
            let optimize: bool = u.arbitrary()?;
            let flat = insert_html_markers(random_program(u));
            let flat = if optimize { optimize_flat(flat) } else { flat };
            let flat = inline_function_calls(flat, should_inline);
            let js = emit(&flat);
            if std::panic::catch_unwind(|| release_module(&js)).is_err() {
                panic!("optimize: {optimize}\n\nFlat:\n{flat}\nJS:\n{js}");
            }
            Ok(())
        });
    }

    #[test]
    fn comments_go_and_strings_stay() {
        let source = indoc! {r#"
            // @flow strict
            const svg = "http://www.w3.org/2000/svg"; // a namespace
            const quote = 'a /* b */ c';
            /*:: type T = {
              a: number,
            }; */
            function f(x /*: number */) /*: number */ {
              return/*: T */x;
            }
            const half = a / 2 /* half */ / b;
            export function g/*:: <A> */(a /*: A */, b /*: A */) /*: [A, A] */ {
              const c /*: [A, A] */ = [a , b ];
              return a+/**/+b;
            }
        "#};
        expect![[r#"

            const svg = "http://www.w3.org/2000/svg"; 
            const quote = 'a /* b */ c';


            function f(x) {
              return x;
            }
            const half = a / 2 / b;
            export function g(a, b) {
              const c = [a, b];
              return a+ +b;
            }
        "#]]
        .assert_eq(&strip_comments_string(source));
    }

    #[test]
    fn a_block_comment_that_spans_lines_still_ends_the_line() {
        assert_eq!(strip_comments_string("return /*\n*/ x"), "return \n x");
    }

    #[test]
    #[should_panic(expected = "template literals")]
    fn a_template_literal_is_rejected() {
        strip_comments_string("const a = `b`;");
    }

    #[test]
    #[should_panic(expected = "regex literal")]
    fn a_regex_literal_is_rejected() {
        strip_comments_string("a.replace(/b/g, c);");
    }

    #[test]
    #[should_panic(expected = "regex literal")]
    fn a_division_without_spaces_is_rejected() {
        strip_comments_string("const a = b/c;");
    }

    #[test]
    #[should_panic(expected = "a string literal is closed on its own line")]
    fn a_string_literal_that_spans_lines_is_rejected() {
        strip_comments_string("const a = \"b\nc\";");
    }

    #[test]
    #[should_panic(expected = "a string literal is closed")]
    fn an_unclosed_string_literal_is_rejected() {
        strip_comments_string("const a = 'b");
    }

    #[test]
    #[should_panic(expected = "a block comment is closed")]
    fn an_unclosed_block_comment_is_rejected() {
        strip_comments_string("const a = b; /* c");
    }

    #[test]
    fn template_literals_and_slashes_in_strings_are_allowed() {
        assert_eq!(
            strip_comments_string(r#"const a = "`/b/g" + '`/';"#),
            r#"const a = "`/b/g" + '`/';"#
        );
    }

    #[test]
    fn runtime_sources_follow_the_release_conventions() {
        for (name, source) in RUNTIME_MODULES {
            for (index, line) in source.lines().enumerate() {
                let at = format!("{name}:{}", index + 1);
                let code = line.trim();
                let words = code.split(|c: char| !(c.is_ascii_alphanumeric() || c == '_'));
                if words.clone().any(|word| PROBES.contains(&word)) && !code.starts_with("import ")
                {
                    let call = PROBES.iter().any(|probe| {
                        code.strip_prefix(probe)
                            .is_some_and(|rest| rest.starts_with('(') && rest.ends_with(");"))
                    });
                    assert!(
                        call,
                        "{at}: a probe is called outside a statement of its own"
                    );
                }
            }
            for line in strip_comments_string(source).lines() {
                if line.starts_with("import ") || line.starts_with("export {") {
                    let single = line.starts_with("import { ") || line.starts_with("export { ");
                    assert!(
                        single && !line.contains(" as ") && line.ends_with(".js\";"),
                        "{name}: `{line}` is not of the form `{{ a, b }} from \"./x.js\";`",
                    );
                }
                if line.starts_with("export {") {
                    assert_eq!(
                        name, RUNTIME_ENTRY,
                        "{name}: `{line}` re-exports outside the entry"
                    );
                }
                assert!(
                    !line.starts_with("var "),
                    "{name}: `{line}` is a top-level var"
                );
                assert!(
                    !line.starts_with("export default"),
                    "{name}: `{line}` is a default export"
                );
            }
        }
    }

    #[test]
    fn the_release_runtime_has_no_probes_comments_or_imports() {
        let runtime = release_runtime();
        for probe in PROBES {
            assert!(!runtime.contains(&format!("{probe}(")), "{probe} is called");
        }
        assert!(!runtime.contains("/*"));
        assert!(!runtime.contains("import "));
    }
}
