use super::*;
use crate::parser::stmt::class::sym_adverb_inner;

/// `input` behind the `::` a declared routine's name may start with: `sub ::x
/// { }` declares `x`. A `::` in front of anything but a name stays, for it is
/// a null name (`sub :: { }`) or an indirect one (`sub ::("x") { }`).
// Cost: O(1).
pub fn after_leading_name_colons(input: &str) -> &str {
    input
        .strip_prefix("::")
        .filter(|name| name.starts_with(|c: char| c.is_alphabetic() || c == '_'))
        .unwrap_or(input)
}

/// Parse a sub name, which can be a regular identifier or an operator-style name
/// like `infix:<+>`, `prefix:<->`, `postfix:<++>`, `circumfix:<[ ]>`.
pub fn parse_sub_name(input: &str) -> PResult<'_, String> {
    let (rest, name) = parse_sub_name_inner(input, false, false)?;
    if let Some(err) = null_operator_error(&name) {
        return Err(err);
    }
    if let Some(err) = operator_name_extension_error(&name, rest, false) {
        return Err(err);
    }
    Ok((rest, name))
}

/// `sub meow:sym<bar> {}`: from language version 6.d on, the `:sym<>` colonpair
/// of a plain (non-operator) subroutine name is reserved for the grammar
/// multi-dispatch convention and raises `X::Syntax::Reserved` (6.c reports it
/// as `X::Syntax::Extension::Category` instead, which is not modelled here).
// Cost: O(|name|).
pub fn reserved_sym_colonpair_error(name: &str) -> Option<PError> {
    let base = name.split(':').next().unwrap_or(name);
    if is_operator_category(base)
        || !(name.contains(":sym<") || name.contains(":sym\u{ab}"))
        || crate::parser::stmt::simple::current_language_version_starts_with("6.c")
    {
        return None;
    }
    let message = "The :sym<> colonpair is reserved";
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.to_string()),
    );
    attrs.insert(
        "reserved",
        crate::ast::compile_error::ErrAttr::str(":sym<>".to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Reserved"),
        attrs,
    );
    Some(PError::fatal_with_exception(
        message.to_string(),
        Box::new(exception),
    ))
}

/// Like [`parse_sub_name`], but also accepts `dispatch:<...>` (e.g.
/// `dispatch:<.?>`, a custom-dispatch override invoked in place of the
/// ordinary `.?method` fallback). Verified against rakudo: `sub
/// dispatch:<.?> {}` raises the same "Cannot add tokens of category
/// 'dispatch'" error `parse_sub_name` raises for every other unknown
/// category, but `method`/`submethod dispatch:<.?>` compiles — `dispatch` is
/// a category valid only on a method-like declaration. Use this from
/// `method`/`submethod` parsing only.
pub fn parse_method_sub_name(input: &str) -> PResult<'_, String> {
    let (rest, name) = parse_sub_name_inner(input, true, true)?;
    if let Some(err) = null_operator_error(&name) {
        return Err(err);
    }
    // A method may use an angle-qualified name for a grammar rule category,
    // such as `method modifier:<null>($/)`. This is an ordinary method name,
    // not an operator category declaration: Rakudo rejects the corresponding
    // plain `sub modifier:<null>`, but accepts it on methods so grammar action
    // classes can implement proto-regex candidates. `parse_sub_name_inner`
    // deliberately leaves unknown categories unconsumed so the plain-sub path
    // can diagnose them; consume that suffix only on the method path.
    if let Some((rest, name)) = consume_method_category_suffix(&name, rest) {
        return Ok((rest, name));
    }
    if let Some(err) = operator_name_extension_error(&name, rest, true) {
        return Err(err);
    }
    Ok((rest, name))
}

/// Consume an angle-qualified extension on a method name that is not one of
/// mutsu's built-in operator categories. Grammar action methods commonly use
/// this spelling (`method modifier:<null>`) to match a `rule modifier:<null>`
/// candidate. Bracketed colon-pair values (`method foo:[bar]`) are left for
/// `operator_name_extension_error`, which matches Rakudo's diagnostic for that
/// form.
fn consume_method_category_suffix<'a>(base: &str, rest: &'a str) -> Option<(&'a str, String)> {
    if let Some(after_open) = rest.strip_prefix(":<") {
        let mut depth = 1u32;
        for (i, ch) in after_open.char_indices() {
            match ch {
                '<' => depth += 1,
                '>' => {
                    depth -= 1;
                    if depth == 0 {
                        let suffix = &after_open[..i];
                        return Some((&after_open[i + 1..], format!("{base}:<{}>", suffix.trim())));
                    }
                }
                _ => {}
            }
        }
    }
    if let Some(after_open) = rest.strip_prefix(":\u{ab}")
        && let Some(end) = after_open.find('\u{bb}')
    {
        let suffix = &after_open[..end];
        let end_with_delimiter = end + '\u{bb}'.len_utf8();
        return Some((
            &after_open[end_with_delimiter..],
            format!("{base}:\u{ab}{}\u{bb}", suffix.trim()),
        ));
    }
    None
}

/// Diagnose an operator-declaration name that `parse_sub_name_inner` could not
/// read, instead of letting it backtrack and report the missing block its
/// failure left behind.
///
/// `rest` is what the name parser did *not* consume. When a `:[…]` or `:<…>`
/// colon pair is still sitting there, the name was meant to declare an operator
/// and something about it is wrong:
///
/// | source | class |
/// | --- | --- |
/// | `sub infix:[/./]`, `sub meow:[bar]` | `X::Syntax::Extension::TooComplex` |
/// | `sub meow:<bar>`, `sub meow:«bar»` | `X::Syntax::Extension::Category` |
///
/// The colon-pair check comes first because rakudo orders them that way:
/// `meow:[bar]` is TooComplex, not Category, even though `meow` is not a
/// category either.
///
/// Legal spellings must keep parsing: `sub meow:foo<bar>` is an extended name
/// (the adverb loop consumes it, so `rest` no longer starts with a colon pair),
/// and `sub infix:["@"]` / `constant sym = "@"; sub infix:[sym]` are consumed by
/// `parse_bracket_op_name`.
pub fn operator_name_extension_error(
    name: &str,
    rest: &str,
    allow_dispatch: bool,
) -> Option<PError> {
    if let Some(after) = rest.strip_prefix(":[") {
        // `parse_bracket_op_name` already declined this bracket (otherwise it
        // would have been consumed), so whatever is inside cannot spell a name.
        let end = super::op_name::find_closing_bracket(after)?;
        let value = after[..end].trim();
        let message = format!("Colon pair value '{value}' too complex to use in name");
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(message.clone()),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Syntax::Extension::TooComplex"),
            attrs,
        );
        return Some(PError::fatal_with_exception(message, Box::new(ex)));
    }
    if !rest.starts_with(":<") && !rest.starts_with(":\u{ab}") {
        return None;
    }
    // A known category leaves nothing here — `parse_sub_name_inner` consumes the
    // symbol — so reaching this point means the category itself is unknown.
    // `trait_auxiliary` is deliberately in mutsu's accepted set even though
    // rakudo rejects it; see `is_operator_category`.
    if is_operator_category(name) || (allow_dispatch && name == "dispatch") {
        return None;
    }
    let message = format!("Cannot add tokens of category '{name}'");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "category",
        crate::ast::compile_error::ErrAttr::str(name.to_string()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Extension::Category"),
        attrs,
    );
    Some(PError::fatal_with_exception(message, Box::new(ex)))
}

/// The categories `<name>:<sym>` may declare an operator for.
///
/// rakudo accepts `infix`, `prefix`, `postfix`, `term`, `circumfix`,
/// `postcircumfix` and `trait_mod` and raises `X::Syntax::Extension::Category`
/// for everything else — including `trait_auxiliary`, which it cannot compile at
/// all (`raku roast/S12-traits/basic.t` dies on its `trait_auxiliary:<is>`).
/// mutsu accepts that spelling, and three currently-passing test files depend on
/// it, so it stays in this set.
pub fn is_operator_category(name: &str) -> bool {
    matches!(
        name,
        "infix"
            | "prefix"
            | "postfix"
            | "term"
            | "circumfix"
            | "postcircumfix"
            | "trait_mod"
            | "trait_auxiliary"
    )
}

/// Detect an operator declaration with an empty (whitespace-only) operator
/// symbol, e.g. `infix:sym< >` or `infix:< >`. Returns `Some(emit_worry)` where
/// `emit_worry` is `true` only for a *truly empty* `<>` symbol (the `infix:<>`
/// form) — that is the one Raku additionally warns about ("Pair with <> really
/// means an empty list"). A whitespace-only symbol (`< >`, `«  »`, `sym< >`)
/// raises the bare panic with no worry. Returns `None` if `name` is not a
/// null-operator declaration.
fn null_operator_detect(name: &str) -> Option<bool> {
    const CATEGORIES: &[&str] = &[
        "infix",
        "prefix",
        "postfix",
        "term",
        "circumfix",
        "postcircumfix",
        "trait_mod",
        "trait_auxiliary",
        "dispatch",
    ];
    let colon = name.find(':')?;
    let cat = &name[..colon];
    if !CATEGORIES.contains(&cat) {
        return None;
    }
    // After the category, the symbol is `<SYM>`, `«SYM»`, or `sym<SYM>`.
    let after = &name[colon + 1..];
    let after = after.strip_prefix("sym").unwrap_or(after);
    let (inner, used_angle) = if let Some(s) = after.strip_prefix('<') {
        (s.strip_suffix('>')?, true)
    } else {
        let s = after.strip_prefix('\u{ab}')?;
        (s.strip_suffix('\u{bb}')?, false)
    };
    if !inner.trim().is_empty() {
        return None;
    }
    // The empty-list worry only fires for a literally empty `<>` symbol, not a
    // whitespace-only one (`< >`).
    Some(used_angle && inner.is_empty())
}

/// Detect an operator declaration with an empty (whitespace-only) operator
/// symbol, e.g. `infix:sym< >` or `infix:< >` -> X::Syntax::Extension::Null.
pub fn null_operator_error(name: &str) -> Option<PError> {
    null_operator_detect(name)?;
    let message = "Null operator is not allowed".to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    let ex = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Extension::Null"),
        attrs,
    );
    Some(PError::fatal_with_exception(message, Box::new(ex)))
}

/// Like [`null_operator_error`], but bundles the fatal `X::Syntax::Extension::Null`
/// panic (carrying `pre`/`post` source spans) together with any compile-time
/// worries into an `X::Comp::Group` — mirroring rakudo's compile-sorrow
/// accumulator. The `<>`-quoted form additionally emits a worry that the `<>`
/// really means an empty list, not the null string.
pub fn null_operator_group_error(name: &str, pre: &str, post: &str) -> Option<PError> {
    let emit_worry = null_operator_detect(name)?;
    let message = "Null operator is not allowed".to_string();
    let mut panic_attrs = crate::ast::compile_error::ErrAttrs::new();
    panic_attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    panic_attrs.insert(
        "pre",
        crate::ast::compile_error::ErrAttr::str(pre.to_string()),
    );
    panic_attrs.insert(
        "post",
        crate::ast::compile_error::ErrAttr::str(post.to_string()),
    );
    let panic = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::Syntax::Extension::Null"),
        panic_attrs,
    );

    // Without an accompanying worry, raku throws the bare panic rather than
    // bundling it into a single-element group.
    if !emit_worry {
        return Some(PError::fatal_with_exception(message, Box::new(panic)));
    }

    let worry_msg = "Pair with <> really means an empty list, not null string; \
                     use :('') to represent the null string, or :() to represent \
                     the empty list more accurately"
        .to_string();
    let mut worry_attrs = crate::ast::compile_error::ErrAttrs::new();
    worry_attrs.insert(
        "payload",
        crate::ast::compile_error::ErrAttr::str(worry_msg.clone()),
    );
    worry_attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(worry_msg),
    );
    let worry = crate::ast::compile_error::CompileError::make_instance(
        Symbol::intern("X::AdHoc"),
        worry_attrs,
    );

    let group = crate::ast::compile_error::CompileError::make_comp_group(
        message.clone(),
        Some(panic),
        vec![],
        vec![worry],
    );
    Some(PError::fatal_with_exception(message, Box::new(group)))
}

pub fn parse_sub_name_inner(input: &str, allow_dispatch: bool, decl: bool) -> PResult<'_, String> {
    let (rest, base) = if let Ok((rest, base)) = ident(input) {
        (rest, base)
    } else {
        let (rest, base) =
            take_while1(input, |c: char| c.is_alphanumeric() || c == '_' || c == '-')?;
        (rest, base.to_string())
    };
    // Handle package-qualified names like List::foo or Foo::Bar::baz
    let (rest, base) = {
        let mut rest = rest;
        let mut name = base;
        while rest.starts_with("::") {
            let after_colons = &rest[2..];
            if let Ok((r, part)) = ident(after_colons) {
                name.push_str("::");
                name.push_str(&part);
                rest = r;
            } else if let Ok((r, part)) = take_while1(after_colons, |c: char| {
                c.is_alphanumeric() || c == '_' || c == '-'
            }) {
                name.push_str("::");
                name.push_str(part);
                rest = r;
            } else {
                break;
            }
        }
        (rest, name)
    };
    // Check for colonpair adverbs like :sym<foo> or :sym«baz»
    //
    // An operator-category base (`infix`, `prefix`, ...) is excluded from the
    // bare-identifier branch below: its symbol always comes bracketed
    // (`infix:<+>`, `infix:sym<+>`), and swallowing a bare word after the colon
    // would hide the `X::Syntax::Extension::Category` diagnostics that
    // `operator_name_extension_error` produces from the unconsumed `rest`.
    // A declaration's name (`decl`) takes it all the same: `method term:none
    // ($/)` is the plain extended name `term:none` in rakudo, which declares
    // no operator.
    let base_is_operator_category =
        is_operator_category(&base) || (allow_dispatch && base == "dispatch");
    let (rest, base) = {
        let mut rest = rest;
        let mut name = base;
        while rest.starts_with(':') && !rest.starts_with(":<") && !rest.starts_with(":<<") {
            let r = &rest[1..];
            if let Ok((r, part)) =
                take_while1(r, |c: char| c.is_alphanumeric() || c == '_' || c == '-')
            {
                let mut r2 = r;
                if r2.starts_with("<<") {
                    // <<...>> delimiter (ASCII double-angle quotes)
                    let after_open = &r2[2..];
                    if let Some(end) = after_open.find(">>") {
                        // Store as «...» internally for consistency
                        name.push(':');
                        name.push_str(part);
                        name.push('\u{ab}');
                        name.push_str(sym_adverb_inner(&after_open[..end]));
                        name.push('\u{bb}');
                        r2 = &after_open[end + 2..];
                        rest = r2;
                        continue;
                    }
                } else if r2.starts_with('<')
                    && let Some(end) = r2.find('>')
                {
                    name.push(':');
                    name.push_str(part);
                    name.push('<');
                    name.push_str(sym_adverb_inner(&r2[1..end]));
                    name.push('>');
                    r2 = &r2[end + 1..];
                    rest = r2;
                    continue;
                } else if r2.starts_with('\u{ab}') {
                    let after_open = &r2['\u{ab}'.len_utf8()..];
                    if let Some(end) = after_open.find('\u{bb}') {
                        name.push(':');
                        name.push_str(part);
                        name.push('\u{ab}');
                        name.push_str(sym_adverb_inner(&after_open[..end]));
                        name.push('\u{bb}');
                        r2 = &after_open[end + '\u{bb}'.len_utf8()..];
                        rest = r2;
                        continue;
                    }
                } else if decl
                    && r2.starts_with(['(', '['])
                    && let Some((r3, text)) =
                        super::colonpair_value::parse_colonpair_paren_value(r2)
                {
                    // `token data:sym(NAWS)`, `method w:a(1+2)`: a colon pair
                    // whose value is known at compile time names `data:sym<naws>`
                    // and `w:a<3>`, as in rakudo. Only a declaration's name
                    // reads it: elsewhere (`require Foo:file($name)`) the
                    // parenthesis is the caller's.
                    name.push(':');
                    name.push_str(part);
                    name.push('<');
                    name.push_str(&text);
                    name.push('>');
                    rest = r3;
                    continue;
                } else if (!base_is_operator_category || decl) && !r2.starts_with(['(', '[']) {
                    // Bare-identifier adverb: `method string:basic ($/)`,
                    // `token gap:spacer {...}`. A legal multi-dispatch variant
                    // name in its own right — the adverb carries no value, so
                    // unlike `:sym<basic>` it binds no `<sym>` literal. Raku
                    // accepts it on `sub`/`method`/`token`/`rule` alike, and
                    // `Config::TOML`'s grammar and Actions class name every one
                    // of their ~48 alternatives this way.
                    //
                    // A `(` immediately after the adverb makes it a colon pair
                    // with a VALUE, not a bare adverb — raku reads
                    // `method bar:common($x)` as adverb `common => $x` (and
                    // duly complains that `$x` is undeclared), while
                    // `method bar:common ($x)` is the bare adverb plus a
                    // signature. The same spelling appears outside declarations
                    // (`require InnerModule:file($name)`, whose name is parsed
                    // by this function), so swallowing it here broke
                    // `roast/S11-modules/require.t`. The space is significant:
                    // do not consume across it.
                    name.push(':');
                    name.push_str(part);
                    rest = r2;
                    continue;
                }
            }
            break;
        }
        (rest, name)
    };
    // Check for operator category names followed by :<...>
    let is_op_category = is_operator_category(&base) || (allow_dispatch && base == "dispatch");
    if is_op_category && rest.starts_with(":<") {
        // Check for :<<...>> (French-quotes / double-angle-bracket) delimiter
        // In Raku, <<>> is an alternate quoting form; the content is the operator symbol.
        // e.g. infix:<< - >> is the same as infix:<->
        if let Some(after_open) = rest.strip_prefix(":<<")
            && let Some(end_pos) = after_open.find(">>")
        {
            let raw_symbol = after_open[..end_pos].trim();
            let after_close = &after_open[end_pos + 2..];
            // Resolve compile-time constants: $var or {name}
            let op_symbol = resolve_operator_symbol(&unescape_operator_symbol(raw_symbol));
            let full_name = format!("{}:<{}>", base, op_symbol);
            return Ok((after_close, full_name));
        }
        // Scan for matching '>' — handle nested <> pairs
        let after_open = &rest[2..];
        let mut depth = 1u32;
        let mut chars = after_open.char_indices();
        while let Some((i, c)) = chars.next() {
            match c {
                '>' => {
                    depth -= 1;
                    if depth == 0 {
                        // The blanks inside the brackets are not part of the
                        // symbol; a blank symbol keeps them for its diagnostic.
                        let written = match after_open[..i].trim() {
                            "" => &after_open[..i],
                            symbol => symbol,
                        };
                        let op_symbol = unescape_operator_symbol(written);
                        let after_close = &after_open[i + 1..];
                        let full_name = format!("{}:<{}>", base, op_symbol);
                        return Ok((after_close, full_name));
                    }
                }
                '<' => depth += 1,
                '\\' => {
                    chars.next();
                }
                _ => {}
            }
        }
        // If we can't find the closing '>', fall through to return the base name
    }
    // Guillemet form: infix:«...» is equivalent to infix:<...>
    // Supports backslash-escaped » inside the delimiters (e.g. «~~>\»»)
    if is_op_category && let Some(after_open) = rest.strip_prefix(":\u{ab}") {
        let mut chars = after_open.char_indices();
        let mut found_end = None;
        while let Some((i, c)) = chars.next() {
            match c {
                '\u{bb}' => {
                    found_end = Some(i);
                    break;
                }
                '\\' => {
                    chars.next(); // skip escaped character
                }
                _ => {}
            }
        }
        if let Some(end_pos) = found_end {
            let raw_symbol = after_open[..end_pos].trim();
            let after_close = &after_open[end_pos + '\u{bb}'.len_utf8()..];
            // Unescape backslash sequences (e.g. \» → »)
            let op_symbol = unescape_guillemet_content(raw_symbol);
            let full_name = format!("{}:<{}>", base, op_symbol);
            return Ok((after_close, full_name));
        }
    }
    // Handle all bracket forms: :['op'], :["op"], :["op1", "op2"], :[sym], :[sym1, sym2]
    if is_op_category
        && rest.starts_with(":[")
        && let Some(result) = parse_bracket_op_name(&rest[2..], &base)
    {
        return Ok(result);
    }
    // A slang's `name` / `identifier` token (Slangify's Piersing fixture) may
    // read a longer declaration name (`sub pass?(|c) {...}`): it runs on the
    // slang host. Not asked for an operator-category name (`infix:<+>`), whose
    // symbol is no identifier.
    let mut base = base;
    let rest = if is_op_category {
        rest
    } else {
        crate::parser::stmt::simple::extend_slang_name(
            crate::parser::stmt::simple::NameSite::Declaration,
            input,
            &mut base,
            rest,
        )?
    };
    Ok((rest, base))
}

/// Refuse a declaration of an operator the compiler reads itself (`=`, `~~`),
/// which no routine can replace.
// Cost: O(1).
pub fn refuse_special_form(category: &str, opname: &str) -> Result<(), PError> {
    let special = match category {
        "infix" => matches!(opname, "=" | ":=" | "::=" | "~~"),
        "prefix" => opname == "|",
        _ => false,
    };
    if !special {
        return Ok(());
    }
    let mut message = format!(
        "Cannot override {category} operator '{opname}', as it is a special form handled \
         directly by the compiler"
    );
    if opname == "~~" {
        message.push_str("\n(consider implementing an ACCEPTS method)");
    }
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    for (key, value) in [
        ("category", category),
        ("opname", opname),
        ("message", &message),
    ] {
        attrs.insert(key, crate::ast::compile_error::ErrAttr::str_from(value));
    }
    let error = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Extension::SpecialForm"),
        attrs,
    );
    Err(PError::fatal_with_exception(message, Box::new(error)))
}

/// Validate that circumfix/postcircumfix operators have exactly 2 delimiter parts.
pub fn validate_categorical_parts(name: &str) -> Result<(), PError> {
    // Determine the category and expected number of parts
    let (category, expected) =
        if name.starts_with("circumfix:<") || name.starts_with("postcircumfix:<") {
            let cat = if name.starts_with("circumfix") {
                "circumfix"
            } else {
                "postcircumfix"
            };
            (cat, 2usize)
        } else if name.starts_with("infix:<") {
            ("infix", 1)
        } else if name.starts_with("prefix:<") {
            ("prefix", 1)
        } else if name.starts_with("postfix:<") {
            ("postfix", 1)
        } else if name.starts_with("term:<") {
            ("term", 1)
        } else {
            return Ok(());
        };

    let delim_start = name.find(":<").unwrap() + 2;
    if let Some(delims) = name[delim_start..].strip_suffix('>') {
        refuse_special_form(category, delims)?;
        let parts: Vec<&str> = delims.split_whitespace().collect();
        if parts.len() > expected {
            return Err(PError::fatal(format!(
                "X::Syntax::AddCategorical::TooManyParts: Too many symbols provided for categorical of type {}; needs only {}",
                category, expected
            )));
        }
        if parts.len() < expected {
            return Err(PError::fatal(format!(
                "X::Syntax::AddCategorical::TooFewParts: Not enough symbols provided for categorical of type {}; needs {}",
                category, expected
            )));
        }
    }
    Ok(())
}

/// Unescape the angle-quoted symbol of an operator name (`infix:<...>`).
///
/// `<...>` is a Q-style quote whose ONLY escapes are the backslash itself and
/// the delimiters, so `infix:<\\\\>` names the one-character operator `\\` while
/// `infix:<\\n>` keeps both characters (checked against rakudo's own
/// `&infix:<...>.name`). The scanner already skips a backslashed character so
/// the closing `>` is found correctly; without this the escape survived into
/// the registered name, so MIDI::Make's `sub infix:<\\\\>` declared a TWO-character
/// operator and its `4\\4` default never matched it (#7954).
// Cost: O(l), l = the symbol's length.
pub fn unescape_operator_symbol(raw: &str) -> String {
    if !raw.contains('\\') {
        return raw.to_string();
    }
    let mut out = String::with_capacity(raw.len());
    let mut chars = raw.chars();
    while let Some(ch) = chars.next() {
        if ch != '\\' {
            out.push(ch);
            continue;
        }
        match chars.next() {
            Some(esc @ ('\\' | '<' | '>')) => out.push(esc),
            Some(other) => {
                out.push('\\');
                out.push(other);
            }
            None => out.push('\\'),
        }
    }
    out
}

/// Resolve compile-time constants in operator symbol names.
/// Handles `$var` (scalar constant) and `{name}` (sigilless constant).
pub fn resolve_operator_symbol(raw: &str) -> String {
    let trimmed = raw.trim();
    // $variable form: look up as compile-time constant
    if let Some(bare_name) = trimmed.strip_prefix('$') {
        // Constants are stored without the $ sigil
        if let Some(value) = super::super::simple::lookup_compile_time_constant(bare_name) {
            return value;
        }
        // Also try with the sigil
        if let Some(value) = super::super::simple::lookup_compile_time_constant(trimmed) {
            return value;
        }
    }
    // {name} form: look up sigilless constant
    if let Some(inner) = trimmed.strip_prefix('{').and_then(|s| s.strip_suffix('}')) {
        let inner = inner.trim();
        if let Some(value) = super::super::simple::lookup_compile_time_constant(inner) {
            return value;
        }
    }
    trimmed.to_string()
}

/// Unescape backslash sequences inside guillemet (« ») delimiters.
/// In this context, backslash only escapes the closing » and itself.
pub fn unescape_guillemet_content(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        if c == '\\' {
            if let Some(next) = chars.next() {
                out.push(next);
            }
        } else {
            out.push(c);
        }
    }
    out
}
