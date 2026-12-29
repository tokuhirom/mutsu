//! The short name of a type, which `.gist` of a type object shows.

/// `name` without the packages in front of each type it names: `Path` for
/// `IO::Path`, `Array[Path]` for `Array[IO::Path]`, `K+{Lo}` for
/// `M::K+{M::Lo}`. `name` is a name for the user
/// ([`super::user_facing_type_name`]).
// Cost: O(n), n = bytes of the name.
pub fn short_type_name(name: &str) -> String {
    let mut short = String::with_capacity(name.len());
    let mut segment = 0;
    let mut chars = name.char_indices().peekable();
    while let Some((at, c)) = chars.next() {
        if c == ':' && name[at..].starts_with("::") && at > segment_start(name, at) {
            chars.next();
            short.truncate(segment);
            continue;
        }
        short.push(c);
        if matches!(c, '[' | ']' | '{' | '}' | '(' | ')' | ',' | '+' | ' ') {
            segment = short.len();
        }
    }
    short
}

/// Where the name that reaches up to byte `at` of `text` begins.
// Cost: O(n), n = bytes of the name in front of `at`.
fn segment_start(text: &str, at: usize) -> usize {
    text[..at]
        .rfind(['[', ']', '{', '}', '(', ')', ',', '+', ' '])
        .map_or(0, |delimiter| delimiter + 1)
}

#[cfg(test)]
mod tests {
    use super::short_type_name;

    #[test]
    fn packages_go_from_every_name() {
        for (name, short) in [
            ("Int", "Int"),
            ("IO::Path", "Path"),
            ("Array[IO::Path]", "Array[Path]"),
            ("M::K+{M::Lo,M::It}", "K+{Lo,It}"),
            ("Hash[M::K,A::B::C]", "Hash[K,C]"),
            ("A::B:D", "B:D"),
            ("A::B(C::D)", "B(D)"),
        ] {
            assert_eq!(short_type_name(name), short);
        }
    }
}
