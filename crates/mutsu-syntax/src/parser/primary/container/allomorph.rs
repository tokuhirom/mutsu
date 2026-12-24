use crate::ast::Literal;
use crate::numeral::parse_numeral;

/// Unescape backslash sequences in a `<...>` word.
/// Per Raku spec, `<...>` is `q:w` quoting which only processes a small set of
/// backslash escapes: `\\` → `\`, `\<` → `<`, `\>` → `>`, `\ ` → space (allows
/// embedded spaces in a word), `\#` → `#`. Other backslash sequences (e.g. `\n`)
/// are kept literally.
fn unescape_angle_word(word: &str) -> String {
    let mut out = String::with_capacity(word.len());
    let mut chars = word.chars();
    while let Some(ch) = chars.next() {
        if ch == '\\'
            && let Some(next) = chars.next()
        {
            match next {
                '\\' => out.push('\\'),
                '<' => out.push('<'),
                '>' => out.push('>'),
                ' ' => out.push(' '),
                '#' => out.push('#'),
                other => {
                    out.push('\\');
                    out.push(other);
                }
            }
        } else {
            out.push(ch);
        }
    }
    out
}

/// Build the value of one quote-word.
///
/// Quote-words *always* yield the allomorph for a number-shaped word — there is
/// no "plain numeric" mode here. Raku's plain `Rat`/`Complex` come from the
/// separate `rat_number` / `complex_number` *literal terms*, which only the
/// `<...>`-as-a-term parser recognises; it unwraps the allomorph built here
/// after consulting [`angle_word_is_numeric_literal`].
pub fn angle_word_literal(word: &str) -> Literal {
    // Raku `<...>` words produce allomorphic types: numeric-looking words
    // become IntStr, RatStr, NumStr, or ComplexStr — values that smartmatch
    // against both their numeric type and Str.
    // The literal keeps the word's text next to its number
    // (`Literal::allomorph`); the host builds the allomorph value from both.

    // Process backslash escapes within the word: `\\` → `\`, `\<`/`\>` → `<`/`>`,
    // `\ ` → space (allows embedded spaces in a word).
    let unescaped_storage;
    let word: &str = if word.contains('\\') {
        unescaped_storage = unescape_angle_word(word);
        unescaped_storage.as_str()
    } else {
        word
    };

    if word.is_empty() {
        return Literal::str_from(word);
    }
    match parse_numeral(word) {
        Ok(number) if !word.trim().is_empty() => Literal::allomorph(word, number),
        _ => Literal::str_from(word),
    }
}

/// Does this `<...>` content read as one of Raku's numeric *literal terms*
/// rather than as quote-words?
///
/// Raku's grammar has dedicated `rat_number` (`<nu/de>`) and `complex_number`
/// (`<re±im i>`) terms that evaluate to a plain `Rat` / `Complex`. Everything
/// else between `<` and `>` is ordinary quote-words and therefore yields the
/// *allomorph*. The distinction is purely syntactic, so the very same number
/// changes type once it is padded with spaces:
///
/// ```text
/// <42/10>    Rat          < 42/10 >    RatStr
/// <1+42i>    Complex      < 1+42i >    ComplexStr
/// ```
///
/// A bare imaginary such as `<42i>` has no real part, so it never matches
/// `complex_number` and stays a `ComplexStr` even when tight.
pub fn angle_word_is_numeric_literal(content: &str) -> bool {
    // Padding whitespace, or any backslash escape, means the content went
    // through quote-words and cannot be a literal term. The one exception is
    // the `\i` imaginary unit of `complex_number` (`<3+Inf\i>` is a Complex).
    let escapes = content.strip_suffix("\\i").unwrap_or(content);
    if content.is_empty() || escapes.contains('\\') || content.chars().any(char::is_whitespace) {
        return false;
    }
    // U+2212 MINUS SIGN is accepted in these literals (roast pins `<5−1i>` as a
    // plain Complex), so normalize it the same way the value parsers do.
    let normalized;
    let content = if content.contains('\u{2212}') {
        normalized = content.replace('\u{2212}', "-");
        normalized.as_str()
    } else {
        content
    };
    if content.ends_with('i') {
        return is_angle_complex_literal(content);
    }
    is_angle_rat_literal(content)
}

/// Raku's `bare_rat_number` production is `signed-integer '/' integer`: the
/// numerator may carry a sign but the denominator may not, so `<+1/2>` is a
/// literal `Rat` while `<1/+3>` is a `RatStr`.
///
/// Rakudo's actual grammar rule is `token bare_rat_number { <?before
/// <.[-−+0..9<>:boxd]>+? '/'> <nu=.signed-integer> '/' <de=integer> }` -- a
/// lookahead that scans only the numerator (up to the first `/`) through a
/// character class that does not include `_`. So an underscore anywhere in
/// the numerator disqualifies the literal (bare `Rat`) reading and the word
/// falls through to the generic allomorph (`RatStr`) path, while an
/// underscore in the denominator does not, since the lookahead never looks
/// past the slash: `<1_0/2>` is a `RatStr` but `<1/1_0>` stays a plain `Rat`.
fn is_angle_rat_literal(word: &str) -> bool {
    let Some((nu, de)) = word.split_once('/') else {
        return false;
    };
    if de.starts_with('+') || de.starts_with('-') {
        return false;
    }
    if nu.contains('_') {
        return false;
    }
    // The lookahead's class has no digit of another script either, so only the
    // denominator may use one (`<1/٣>`).
    is_angle_integer_literal(nu)
        && (is_angle_integer_literal(de)
            || is_angle_integer_literal(&crate::numeral::ascii_digits(de)))
}

fn is_angle_integer_literal(s: &str) -> bool {
    !s.is_empty() && (parse_angle_int(s).is_some() || parse_angle_bigint(s).is_some())
}

/// Underscores inside a numeral must be "isolated" (Raku's `decint` /
/// `hexint` / etc. productions are all `[\d+]+ % '_'`): not leading, not
/// trailing, and never doubled. `rest` is the numeral text after any sign
/// has been stripped (a radix prefix, if present, is still attached, but
/// that's fine -- a digit/letter is never adjacent to itself in a way that
/// would falsely trip these checks).
fn has_isolated_underscores(rest: &str) -> bool {
    !rest.starts_with('_') && !rest.ends_with('_') && !rest.contains("__")
}

fn parse_angle_bigint(s: &str) -> Option<num_bigint::BigInt> {
    let (sign_neg, rest) = if let Some(rest) = s.strip_prefix('+') {
        (false, rest)
    } else if let Some(rest) = s.strip_prefix('-') {
        (true, rest)
    } else {
        (false, s)
    };
    if rest.is_empty() || !has_isolated_underscores(rest) {
        return None;
    }
    let clean: String = rest.chars().filter(|c| *c != '_').collect();
    if clean.is_empty() {
        return None;
    }
    // Support 0x, 0b, 0o prefixes
    let val = if let Some(hex) = clean
        .strip_prefix("0x")
        .or_else(|| clean.strip_prefix("0X"))
    {
        num_bigint::BigInt::parse_bytes(hex.as_bytes(), 16)?
    } else if let Some(bin) = clean
        .strip_prefix("0b")
        .or_else(|| clean.strip_prefix("0B"))
    {
        num_bigint::BigInt::parse_bytes(bin.as_bytes(), 2)?
    } else if let Some(oct) = clean
        .strip_prefix("0o")
        .or_else(|| clean.strip_prefix("0O"))
    {
        num_bigint::BigInt::parse_bytes(oct.as_bytes(), 8)?
    } else {
        clean.parse::<num_bigint::BigInt>().ok()?
    };
    if sign_neg { Some(-val) } else { Some(val) }
}

/// Parse an integer that may have a 0x/0b/0o prefix, sign, or underscores.
fn parse_angle_int(s: &str) -> Option<i64> {
    let (sign, rest) = if let Some(rest) = s.strip_prefix('+') {
        (1i64, rest)
    } else if let Some(rest) = s.strip_prefix('-') {
        (-1i64, rest)
    } else {
        (1i64, s)
    };
    if rest.is_empty() || !has_isolated_underscores(rest) {
        return None;
    }
    let clean: String = rest.chars().filter(|c| *c != '_').collect();
    if clean.is_empty() {
        return None;
    }
    if let Some(hex) = clean
        .strip_prefix("0x")
        .or_else(|| clean.strip_prefix("0X"))
    {
        return i64::from_str_radix(hex, 16).ok().map(|n| sign * n);
    }
    if let Some(bin) = clean
        .strip_prefix("0b")
        .or_else(|| clean.strip_prefix("0B"))
    {
        return i64::from_str_radix(bin, 2).ok().map(|n| sign * n);
    }
    if let Some(oct) = clean
        .strip_prefix("0o")
        .or_else(|| clean.strip_prefix("0O"))
    {
        return i64::from_str_radix(oct, 8).ok().map(|n| sign * n);
    }
    clean.parse::<i64>().ok().map(|n| sign * n)
}

/// The number of a literal term [`angle_word_is_numeric_literal`] accepts.
///
/// A complex term reads its parts as `Num`s, so the sign of a zero stays
/// (`<-0-0i>`); the same text as a word reads them as `Int`s, which have no
/// negative zero.
// Cost: O(n), n = length of `term`.
pub fn angle_number_term(term: &str) -> Literal {
    match crate::numeral_text::parse_complex_text(&term.replace('\u{2212}', "-")) {
        Some(((re, im), true)) => Literal::complex(re, im),
        _ => angle_word_literal(term).without_allomorph(),
    }
}

/// Whether a word is Raku's `complex_number` term, the full `re±im i`. A pure
/// imaginary like `42i` is quote-words, so it stays a `ComplexStr`.
fn is_angle_complex_literal(word: &str) -> bool {
    matches!(
        crate::numeral_text::parse_complex_text(word),
        Some((_, true))
    )
}
