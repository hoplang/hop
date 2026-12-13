pub const BLOCKED_URL: &str = "about:invalid#unsafe-url";

pub fn url_filter(url: &str) -> &str {
    let mut chars = url
        .chars()
        .skip_while(|c| *c <= ' ')
        .filter(|c| !matches!(c, '\t' | '\n' | '\r'));
    let javascript = "javascript:".chars().all(|expected| {
        chars
            .next()
            .is_some_and(|c| c.to_ascii_lowercase() == expected)
    });
    match javascript {
        true => BLOCKED_URL,
        false => url,
    }
}

#[cfg(test)]
mod tests {
    use super::{BLOCKED_URL, url_filter};

    #[test]
    fn blocks_javascript_urls_as_the_browser_reads_them() {
        for (url, blocked) in [
            ("javascript:alert(1)", true),
            ("JaVaScRiPt:alert(1)", true),
            ("\u{0}javascript:alert(1)", true),
            ("\u{1f}javascript:alert(1)", true),
            (" \t\n javascript:alert(1)", true),
            ("java\tscript:alert(1)", true),
            ("java\nscript:alert(1)", true),
            ("j\ra\tv\na\rs\tc\nr\ri\tp\nt\r:alert(1)", true),
            ("javascript\t:alert(1)", true),
            ("javascript:", true),
            ("javascript://%0Aalert(1)", true),
            ("javascript", false),
            ("javascript\u{0}:alert(1)", false),
            ("java script:alert(1)", false),
            ("\u{a0}javascript:alert(1)", false),
            ("javaſcript:alert(1)", false),
            ("javascripţ:alert(1)", false),
            ("javascript&colon;alert(1)", false),
            ("/javascript:alert(1)", false),
            ("./javascript:alert(1)", false),
            ("data:text/html,<script>alert(1)</script>", false),
            ("vbscript:msgbox(1)", false),
            ("https://a.example/", false),
            ("", false),
        ] {
            let expected = match blocked {
                true => BLOCKED_URL,
                false => url,
            };
            assert_eq!(url_filter(url), expected, "url_filter({url:?})");
        }
    }
}
