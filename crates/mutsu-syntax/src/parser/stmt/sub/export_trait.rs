//! Export tags on routine declarations.
use super::*;

pub fn parse_export_trait_tags(input: &str) -> PResult<'_, Vec<String>> {
    let mut tags = Vec::new();
    let (mut rest, _) = ws(input)?;
    if !rest.starts_with('(') {
        return Ok((rest, tags));
    }
    crate::parser::stmt::class::reject_export_value(rest)?;

    let after_open = &rest[1..];
    let mut depth = 1usize;
    let mut end: Option<usize> = None;
    for (i, ch) in after_open.char_indices() {
        match ch {
            '(' => depth += 1,
            ')' => {
                depth -= 1;
                if depth == 0 {
                    end = Some(i);
                    break;
                }
            }
            _ => {}
        }
    }
    let end = end.ok_or_else(|| PError::expected("closing ')' in export trait"))?;
    let inner = &after_open[..end];
    rest = &after_open[end + 1..];

    let mut i = 0usize;
    while i < inner.len() {
        let c = inner[i..].chars().next().unwrap_or('\0');
        let c_len = c.len_utf8();
        if c.is_whitespace() || c == ',' {
            i += c_len;
            continue;
        }
        // An embedded comment (`is export(#`( c ) :a)`, #22962).
        if c == '#' {
            let (after, _) = ws(&inner[i..])?;
            i = inner.len() - after.len();
            continue;
        }
        if c == ':' {
            i += c_len;
            if let Some(next) = inner[i..].chars().next()
                && next == '!'
            {
                i += next.len_utf8();
            }
            let start = i;
            while i < inner.len() {
                let ch = inner[i..].chars().next().unwrap_or('\0');
                if ch.is_alphanumeric() || ch == '_' || ch == '-' {
                    i += ch.len_utf8();
                } else {
                    break;
                }
            }
            if i > start {
                let tag = inner[start..i].to_string();
                if !tags.iter().any(|t| t == &tag) {
                    tags.push(tag);
                }
            }
            continue;
        }
        // A bare identifier (no `:` adverb prefix) inside `export(...)` is a term
        // reference, not an export tag (`export(:FOO)` is the tag form). An
        // undeclared bare name there is X::Undeclared::Symbols, matching rakudo,
        // which looks it up as the routine `&WTF` while applying the trait
        // (#20060).
        if c.is_alphabetic() || c == '_' {
            let start = i;
            while i < inner.len() {
                let ch = inner[i..].chars().next().unwrap_or('\0');
                if ch.is_alphanumeric() || ch == '_' || ch == '-' || ch == ':' {
                    i += ch.len_utf8();
                } else {
                    break;
                }
            }
            let name = &inner[start..i];
            // A constant spelled out as colon pairs (`constant TAGS = |(:a,
            // :b)`) names the tags its pairs carry, as rakudo reads it when it
            // applies the trait at compile time (FindBin's `OPTION-TAGS`).
            if let Some(keys) = crate::parser::stmt::simple::lookup_export_tag_constant(name) {
                for tag in keys {
                    if !tags.contains(&tag) {
                        tags.push(tag);
                    }
                }
                continue;
            }
            return Err(PError::fatal(format!(
                "X::Undeclared::Symbols: Undeclared routine:\n    &{} used at line -1",
                name
            )));
        }
        i += c_len;
    }

    let (rest, _) = ws(rest)?;
    Ok((rest, tags))
}
