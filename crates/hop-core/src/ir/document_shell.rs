use crate::html::write_escaped_html;
use crate::ir::flat_to_js::RELEASE_RUNTIME_SPECIFIER;
use crate::ir::wire_format::write_encoded_string;

#[derive(Debug, Clone, PartialEq)]
pub struct DocumentShell {
    pub before_head: String,
    pub after_head: String,
    pub after_body: &'static str,
}

#[derive(Debug, Clone, Copy)]
pub enum IslandInjection<'a> {
    Release {
        runtime_src: &'a str,
        module_src: &'a str,
    },
    Dev {
        module_src: &'a str,
    },
}

impl DocumentShell {
    pub fn new(
        stylesheet_href: Option<&str>,
        script_src: Option<&str>,
        islands: Option<IslandInjection<'_>>,
    ) -> Self {
        let mut before_head = String::from(concat!(
            "<!doctype html>\n",
            "<html>\n",
            "<head>\n",
            "<meta charset=\"utf-8\">\n",
            "<meta content=\"width=device-width, initial-scale=1\" name=\"viewport\">\n",
        ));
        match islands {
            Some(IslandInjection::Release {
                runtime_src,
                module_src,
            }) => {
                before_head.push_str("<script type=\"importmap\">{\"imports\":{");
                write_encoded_string(RELEASE_RUNTIME_SPECIFIER, &mut before_head);
                before_head.push(':');
                write_encoded_string(runtime_src, &mut before_head);
                before_head.push_str("}}</script>\n");
                before_head.push_str("<link rel=\"modulepreload\" href=\"");
                write_escaped_html(runtime_src, &mut before_head).unwrap();
                before_head.push_str("\">\n<script type=\"module\" src=\"");
                write_escaped_html(module_src, &mut before_head).unwrap();
                before_head.push_str("\"></script>\n");
            }
            Some(IslandInjection::Dev { module_src }) => {
                before_head.push_str("<link rel=\"modulepreload\" data-hop-islands href=\"");
                write_escaped_html(module_src, &mut before_head).unwrap();
                before_head.push_str("\">\n");
            }
            None => {}
        }
        let mut after_head = String::new();
        if let Some(href) = stylesheet_href {
            after_head.push_str("<link rel=\"stylesheet\" href=\"");
            write_escaped_html(href, &mut after_head).unwrap();
            after_head.push_str("\">\n");
        }
        if let Some(src) = script_src {
            after_head.push_str("<script type=\"module\" src=\"");
            write_escaped_html(src, &mut after_head).unwrap();
            after_head.push_str("\"></script>\n");
        }
        after_head.push_str("</head>\n<body>");
        DocumentShell {
            before_head,
            after_head,
            after_body: "</body></html>",
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use expect_test::{Expect, expect};

    fn check(shell: DocumentShell, expected: Expect) {
        expected.assert_eq(&format!(
            "{}{}{}",
            shell.before_head, shell.after_head, shell.after_body
        ));
    }

    #[test]
    fn has_the_fixed_markup_without_host_additions() {
        check(
            DocumentShell::new(None, None, None),
            expect![[r#"
                <!doctype html>
                <html>
                <head>
                <meta charset="utf-8">
                <meta content="width=device-width, initial-scale=1" name="viewport">
                </head>
                <body></body></html>"#]],
        );
    }

    #[test]
    fn adds_a_stylesheet_link_to_the_end_of_the_head() {
        check(
            DocumentShell::new(Some("/styles-deadbeef.css"), None, None),
            expect![[r#"
                <!doctype html>
                <html>
                <head>
                <meta charset="utf-8">
                <meta content="width=device-width, initial-scale=1" name="viewport">
                <link rel="stylesheet" href="/styles-deadbeef.css">
                </head>
                <body></body></html>"#]],
        );
    }

    #[test]
    fn adds_a_script_after_the_stylesheet() {
        check(
            DocumentShell::new(
                Some("/styles-deadbeef.css"),
                Some("/scripts-deadbeef.js"),
                None,
            ),
            expect![[r#"
                <!doctype html>
                <html>
                <head>
                <meta charset="utf-8">
                <meta content="width=device-width, initial-scale=1" name="viewport">
                <link rel="stylesheet" href="/styles-deadbeef.css">
                <script type="module" src="/scripts-deadbeef.js"></script>
                </head>
                <body></body></html>"#]],
        );
    }

    #[test]
    fn escapes_the_href_and_the_src() {
        check(
            DocumentShell::new(Some("/a\"b&c.css"), Some("/a\"b&c.js"), None),
            expect![[r#"
                <!doctype html>
                <html>
                <head>
                <meta charset="utf-8">
                <meta content="width=device-width, initial-scale=1" name="viewport">
                <link rel="stylesheet" href="/a&quot;b&amp;c.css">
                <script type="module" src="/a&quot;b&amp;c.js"></script>
                </head>
                <body></body></html>"#]],
        );
    }
}
