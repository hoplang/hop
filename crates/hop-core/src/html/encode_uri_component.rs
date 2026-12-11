pub fn encode_uri_component(string: &str) -> String {
    const HEX: &[u8; 16] = b"0123456789ABCDEF";
    let mut encoded = String::with_capacity(string.len());
    for byte in string.bytes() {
        match byte {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' => {
                encoded.push(char::from(byte));
            }
            _ => {
                encoded.push('%');
                encoded.push(char::from(HEX[usize::from(byte >> 4)]));
                encoded.push(char::from(HEX[usize::from(byte & 0xF)]));
            }
        }
    }
    encoded
}

#[cfg(test)]
mod tests {
    use super::encode_uri_component;

    #[test]
    fn encodes_every_byte_outside_the_unreserved_set() {
        for (string, expected) in [
            ("", ""),
            ("AZaz09-._~", "AZaz09-._~"),
            ("A B", "A%20B"),
            ("!'()*", "%21%27%28%29%2A"),
            ("a=1&b=2/?#", "a%3D1%26b%3D2%2F%3F%23"),
            ("%", "%25"),
            ("\u{0}\u{7F}", "%00%7F"),
            ("é", "%C3%A9"),
            ("😀", "%F0%9F%98%80"),
        ] {
            assert_eq!(
                encode_uri_component(string),
                expected,
                "encode_uri_component({string:?})"
            );
        }
    }
}
