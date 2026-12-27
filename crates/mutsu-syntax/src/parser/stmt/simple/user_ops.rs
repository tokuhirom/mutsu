use super::*;

pub fn is_user_declared_prefix_sub(symbol: &str) -> bool {
    let op_name = format!("prefix:<{}>", symbol);
    is_user_declared_sub(&op_name)
}

pub fn is_user_declared_postfix_sub(symbol: &str) -> bool {
    let op_name = format!("postfix:<{}>", symbol);
    is_user_declared_sub(&op_name)
}

/// A sigil can also be a user-defined prefix operator, but an adjacent sigil
/// variable keeps its ordinary lexical meaning.  In particular, Math::Matrix
/// exports `prefix:<@>`; matching that operator before primary parsing turns
/// every `@array` into a call to the imported operator instead of an ArrayVar.
/// Other sigil-prefixed forms remain available wherever the parser can
/// disambiguate them from these ordinary variable/contextualizer forms.
fn starts_sigil_variable(input: &str, op: &str) -> bool {
    // The probe is a real parse; the bare `%`/`@` it may mint is discarded.
    let anon_states_before = super::current_scope_anon_state_count();
    let parsed = match op {
        "@" => crate::parser::primary::var::array_var(input),
        "%" => crate::parser::primary::var::hash_var(input),
        "&" => crate::parser::primary::var::code_var(input),
        _ => return false,
    };
    super::truncate_current_scope_anon_states(anon_states_before);
    if let Ok((rest, _)) = parsed
        && rest.len() < input.len()
    {
        return true;
    }
    // The sigil parsers intentionally leave contextualizer circumfixes to the
    // primary/container layer.  Reserve those adjacent forms here as well.
    matches!(
        (op, input.as_bytes().get(1).copied()),
        ("@" | "%" | "&", Some(b'(' | b'[' | b'{'))
    )
}

/// Match a user-declared prefix operator against the current input.
/// Returns `(full_name, consumed_len)` when input begins with an in-scope
/// `prefix:<...>` operator symbol.
pub fn match_user_declared_prefix_op(input: &str) -> Option<(String, usize)> {
    if !crate::parser::expr::USER_PREFIX_STARTS.may_start(input) {
        return None;
    }
    // Phase 1 (scope table borrowed): collect the operators the input starts
    // with. The sigil-variable probe of phase 2 is a real parse, which mints
    // and records anonymous state names in this same table, so it must run
    // after the borrow is released (a nested `borrow_mut` panics).
    let candidates: Vec<(String, usize)> = SCOPES.with(|s| {
        let scopes = s.borrow();
        let mut out = Vec::new();
        for scope in scopes.iter().rev() {
            for name in &scope.prefix_operator_subs {
                let op = name
                    .strip_prefix("prefix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .expect("prefix operator index contains canonical names");
                if !input.starts_with(op) {
                    continue;
                }
                let consumed = op.len();
                // For word-like operators, require identifier boundary. A
                // trailing `-` does not make an operator word-like: `-` is an
                // identifier character only *inside* a name, so a user
                // `prefix:<->` must still match `-Foo.new` (Moneys).
                // The word goes on in any script: `非數` is not `非` applied to `數`.
                let next = input[consumed..].chars().next();
                if op.ends_with(|c: char| c.is_alphabetic() || c.is_ascii_digit() || c == '_')
                    && next.is_some_and(|c| {
                        // `neg(1)` calls a routine of that name.
                        c == '('
                            || c.is_alphabetic()
                            || c.is_ascii() && crate::parser::helpers::is_ident_char(Some(c as u8))
                    })
                {
                    continue;
                }
                out.push((name.clone(), consumed));
            }
        }
        out
    });
    let mut best: Option<(String, usize)> = None;
    for (name, consumed) in candidates {
        if best
            .as_ref()
            .is_some_and(|(_, best_len)| consumed <= *best_len)
        {
            continue;
        }
        let op = &input[..consumed];
        if starts_sigil_variable(input, op) {
            continue;
        }
        best = Some((name, consumed));
    }
    best
}

/// Match a user-declared postfix operator against the current input.
/// Returns `(full_name, consumed_len)` when input begins with an in-scope
/// `postfix:<...>` operator symbol.
pub fn match_user_declared_postfix_op(input: &str) -> Option<(String, usize)> {
    if !crate::parser::expr::USER_POSTFIX_STARTS.may_start(input) {
        return None;
    }
    SCOPES.with(|s| {
        let scopes = s.borrow();
        fn op_of(name: &str) -> Option<&str> {
            name.strip_prefix("postfix:<")?.strip_suffix('>')
        }
        // No declared postfix starts here (the common case, once per term):
        // answer without building the candidate list (#22586).
        if !scopes.iter().any(|scope| {
            (scope.postfix_operator_subs.iter())
                .any(|name| op_of(name).is_some_and(|op| input.starts_with(op)))
        }) {
            return None;
        }
        let ops: Vec<(&String, &str)> = scopes
            .iter()
            .rev()
            .flat_map(|scope| scope.postfix_operator_subs.iter())
            .filter_map(|name| {
                name.strip_prefix("postfix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .map(|op| (name, op))
            })
            .collect();

        // A word-like operator needs an identifier boundary after it, or we matched inside
        // a longer name rather than an operator.
        let word_like = |op: &str| {
            op.as_bytes()
                .last()
                .copied()
                .is_some_and(|b| crate::parser::helpers::is_ident_char(Some(b)))
        };
        let starts_ident = |rest: &str| {
            rest.as_bytes()
                .first()
                .copied()
                .is_some_and(|b| crate::parser::helpers::is_ident_char(Some(b)))
        };
        // Alphabetic postfixes chain (`4kVW` is `W(V(k(4)))`), so what follows a word-like
        // operator is a boundary as long as it can be peeled off by further declared
        // postfixes. `4.7keys` still has no such peeling and stays one identifier.
        let chain_ok = |mut rest: &str| {
            while starts_ident(rest) {
                let Some(next) = ops
                    .iter()
                    .map(|(_, op)| *op)
                    .filter(|op| rest.starts_with(op))
                    .max_by_key(|op| op.len())
                else {
                    return false;
                };
                rest = &rest[next.len()..];
            }
            true
        };

        let mut best: Option<(String, usize)> = None;
        for (name, op) in &ops {
            if !input.starts_with(op) {
                continue;
            }
            let consumed = op.len();
            let rest = &input[consumed..];
            if word_like(op) && !chain_ok(rest) {
                continue;
            }
            if best
                .as_ref()
                .is_none_or(|(_, best_len)| consumed > *best_len)
            {
                best = Some(((*name).clone(), consumed));
            }
        }
        best
    })
}

/// Check if an operator symbol would conflict with core language syntax.
/// These operators are registered as subs but should not be matched as infix
/// operators during expression parsing because they have fixed syntactic meaning.
fn is_syntax_conflicting_infix(op: &str) -> bool {
    matches!(
        op,
        ";" | ")" | "]" | "}" | "," | ":" | "=" | "=>" | "(" | "["
    )
}

/// Check whether a given operator symbol is registered as a user-defined
/// `infix:<...>` in the current lexical scope.
pub fn is_user_defined_infix(symbol: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        let canonical = format!("infix:<{symbol}>");
        scopes
            .iter()
            .rev()
            .any(|scope| scope.user_subs.contains(&canonical))
    })
}

/// Match a user-declared infix operator (symbol form) against the current input.
/// Returns `(symbol, consumed_len)` when input begins with an in-scope
/// `infix:<...>` operator symbol. This handles both non-alphabetic symbols
/// (e.g. `©`, `×`) and mixed symbols containing non-word characters (e.g. `_<_`).
pub fn match_user_declared_infix_symbol_op(input: &str) -> Option<(String, usize)> {
    if !crate::parser::expr::USER_INFIX_STARTS.may_start(input) {
        return None;
    }
    SCOPES.with(|s| {
        let scopes = s.borrow();
        let mut best: Option<(String, usize)> = None;

        for scope in scopes.iter().rev() {
            for name in &scope.infix_operator_subs {
                let op = name
                    .strip_prefix("infix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .expect("infix operator index contains canonical names");
                if op.is_empty() {
                    continue;
                }
                // Skip operators whose symbols conflict with language syntax
                if is_syntax_conflicting_infix(op) {
                    continue;
                }
                if !input.starts_with(op)
                    || crate::parser::expr::precedence::brace_goal::stops_expression(op)
                {
                    continue;
                }
                // A `multi` redeclaring a core set operator extends it and keeps
                // its precedence, so the core parser keeps the token.
                if matches!(
                    op,
                    "\u{222a}"
                        | "\u{2229}"
                        | "\u{228d}"
                        | "\u{228e}"
                        | "\u{2216}"
                        | "\u{2296}"
                        // The chaining membership operators (the subset ones keep a separate
                        // user spelling, `t/lang/operators/infix-set-compare-user-import.t`).
                        | "\u{2208}"
                        | "\u{2209}"
                        | "\u{220b}"
                        | "\u{220c}"
                ) && !scope.op_precedence.contains_key(name.as_str())
                {
                    continue;
                }
                let consumed = op.len();
                // A declared bare `X` / `Z` does not claim the front of a longer
                // metaoperator token (`X+`, `Z~`, `X[&f]`): that token wins.
                if matches!(op, "X" | "Z")
                    && crate::parser::expr::precedence_meta_ops::parse_meta_op_spelling(input)
                        .is_some_and(|(_, _, len)| len > consumed)
                {
                    continue;
                }
                // Nor does a declared `..` claim the front of `..^` or `...`.
                if matches!(op, ".." | "^..") && input[consumed..].starts_with(['^', '.']) {
                    continue;
                }
                // A user operator ending in `=` must not claim a strict prefix of
                // a longer `=`-chain token the core parser owns (a declared
                // `infix:<==>` must not swallow two of `===`'s three `=` and
                // leave a lone `=` behind, exactly as a declared `infix:<->`
                // must not swallow the `-` of `->` below). Every core
                // relational/equality operator in this family (`==`, `===`,
                // `<=`, `>=`, ...) extends by one more `=`, and nothing in the
                // language lets a user infix be immediately followed by a bare
                // `=` with some other meaning. Unlike the `op.len() == 1` block
                // below, this applies at any operator length: `IP::Addr`'s
                // `multi infix:<==>(...) is export` broke every later `===` in
                // the importing file without it (ecosystem `IP::Addr`).
                if op.ends_with('=') && input[consumed..].starts_with('=') {
                    continue;
                }
                // A single-character symbol op must not be matched when it is
                // actually the prefix of a longer *reserved* token: the pointy /
                // return arrow (`->`, `-->`), auto-increment/decrement (`++`,
                // `--`), or a compound assignment (`-=`, `+=`, ...). The core
                // operator parsers (e.g. `parse_additive_op`) apply the same
                // guards; without them here a user `infix:<->` would make the `-`
                // in a `for @a -> $x { }` pointy block parse as subtraction and
                // then choke on the stray `>`.
                if op.len() == 1 {
                    let after = &input[consumed..];
                    let c0 = op.as_bytes()[0];
                    // pointy / return arrow: `->` / `-->`
                    if c0 == b'-' && after.starts_with('>') {
                        continue;
                    }
                    // doubled auto-increment / decrement: `++` / `--`
                    if (c0 == b'+' || c0 == b'-') && after.as_bytes().first() == Some(&c0) {
                        continue;
                    }
                    // A longer built-in infix spelled with this character as
                    // its first half wins by longest-token matching: the
                    // numeric/string/boolean bitwise ops (`+&`, `+|`, `+^`,
                    // `+<`, `+>`, `~&`, ..., `?|`), `**`, `//` and `~~`.
                    // Without this, a module's `multi sub infix:<+>(Point,
                    // Point)` (ecosystem EC) made every later `$s[0] +&= 8`
                    // parse as `+` followed by a stray `&=`.
                    let next = after.as_bytes().first().copied();
                    let longer_builtin = match c0 {
                        b'+' => matches!(next, Some(b'&' | b'|' | b'^' | b'<' | b'>')),
                        b'~' => matches!(next, Some(b'&' | b'|' | b'^' | b'<' | b'>' | b'~')),
                        b'?' => matches!(next, Some(b'&' | b'|' | b'^')),
                        b'*' => next == Some(b'*'),
                        b'/' => next == Some(b'/'),
                        // `&&`, `||`, `^^`, `%%` and the ranges `..` / `^..`
                        // (#19921: Duckula's `multi sub infix:<&>` made every
                        // later `&&` in the file a parse error).
                        b'&' => next == Some(b'&'),
                        b'|' => next == Some(b'|'),
                        b'^' => matches!(next, Some(b'^' | b'.')),
                        b'%' => next == Some(b'%'),
                        b'.' => next == Some(b'.'),
                        _ => false,
                    };
                    if longer_builtin {
                        continue;
                    }
                    // compound assignment `op=` (but not `op==` / `op=>`)
                    if after.starts_with('=')
                        && !after.starts_with("==")
                        && !after.starts_with("=>")
                    {
                        continue;
                    }
                }
                // For word-like operators, require identifier boundary.
                if op
                    .as_bytes()
                    .last()
                    .copied()
                    .is_some_and(|b| crate::parser::helpers::is_ident_char(Some(b)))
                    && input
                        .as_bytes()
                        .get(consumed)
                        .copied()
                        .is_some_and(|b| crate::parser::helpers::is_ident_char(Some(b)))
                {
                    continue;
                }
                if best
                    .as_ref()
                    .is_none_or(|(_, best_len)| consumed > *best_len)
                {
                    best = Some((op.to_string(), consumed));
                }
            }
        }
        best
    })
}

/// Register a user-declared term symbol.
/// The canonical name can be in `term:<...>` form or a plain identifier
/// (for sigilless variables declared with `my \name`).
pub fn register_user_term_symbol(name: &str) {
    let symbol = if let Some(s) = name
        .strip_prefix("term:<")
        .and_then(|s| s.strip_suffix('>'))
    {
        s.to_string()
    } else if !name.starts_with('$')
        && !name.starts_with('@')
        && !name.starts_with('%')
        && !name.starts_with('&')
    {
        // Plain identifier (sigilless variable): use name as both symbol and canonical name
        name.to_string()
    } else {
        // Sigiled variables ($x, @x, %x) are not term symbols
        return;
    };
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current
            .term_symbols
            .insert(symbol, TermBinding::Value(name.to_string()));
    });
}

/// Register the sigilless variable or parameter `name` as a term.
// Cost: O(1) expected.
pub fn register_sigilless_variable(name: &str) {
    register_user_term_symbol(name);
    note_run_time_term(name);
}

/// Note that the term `name` of the current scope has no value to read at
/// compile time.
// Cost: O(1) expected.
pub fn note_run_time_term(name: &str) {
    SCOPES.with(|s| {
        if let Some(scope) = s.borrow_mut().last_mut() {
            scope.run_time_terms.insert(name.to_string());
        }
    });
}

/// Whether the innermost declaration of the term `name` is a sigilless
/// variable or parameter, or a constant that holds a `$x`.
// Cost: O(s), s = open scopes.
pub fn names_a_run_time_term(name: &str) -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find(|scope| scope.term_symbols.contains_key(name) || scope.has_user_type(name))
            .is_some_and(|scope| scope.run_time_terms.contains(name))
    })
}

/// Register a value term whose spelling starts with a sigil
/// (`constant term:<$bar> = ...` declares the term `$bar`). Such a term is
/// matched before the variable parsers see the sigil, so `$bar` means the
/// bound value -- the way a sigilless `constant bar` does -- rather than a
/// lexical scalar that was never declared. `register_user_term_symbol`
/// deliberately refuses sigiled names, since `constant $x` is a variable.
pub fn register_user_sigiled_value_term(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current
            .term_symbols
            .insert(name.to_string(), TermBinding::Value(name.to_string()));
    });
}

/// Whether `name` is an in-scope **non-callable** term symbol (a sigilless
/// `my \foo` / `constant \foo`, i.e. a `TermBinding::Value`). Such a symbol is a
/// complete term that takes no arguments, so a bare occurrence of it — e.g. in a
/// ternary then-branch (`… ?? foo !! …`) — is a full expression, not a listop
/// head that could gobble the `!!`. Callable term symbols are excluded (they may
/// take args). Matches on the canonical name, as stored for a `BareWord`.
pub fn is_user_declared_value_term(name: &str) -> bool {
    let lookup_name = name;
    SCOPES.with(|s| {
        s.borrow().iter().rev().any(|scope| {
            scope
                .term_symbols
                .get(lookup_name)
                .is_some_and(|b| matches!(b, TermBinding::Value(_)))
        })
    })
}

/// Whether `name` is declared, in any enclosing parse scope, as *any* kind of
/// symbol whose bare occurrence is a term: a routine, a type (class / role /
/// grammar / enum / subset), a value of a user-declared enum, a sigilless term
/// symbol (`my \foo`, `constant foo`, `term:<foo>`), or a sigilless value term
/// imported from a scanned module.
///
/// This is the union the quote-language shadowing rule needs (see
/// `crate::parser::quote_shadow`): rakudo lets *any* declaration of a name kill
/// the quote language spelled that way, so asking about one registry at a time
/// — as the old per-quote-name guards did — could only ever be half right.
pub fn is_declared_symbol_name(name: &str) -> bool {
    if name.is_empty() {
        return false;
    }
    SCOPES.with(|s| {
        s.borrow().iter().rev().any(|scope| {
            scope.user_subs.contains(name)
                || scope.has_user_type(name)
                || scope.user_enum_values.contains(name)
                || scope.term_symbols.contains_key(name)
                || scope.imported_value_terms.contains(name)
        })
    })
}

/// Records a `use` of a module whose source the parse cannot find.
// Cost: O(1).
pub(super) fn note_unknown_module() {
    SCOPES.with(|s| {
        if let Some(scope) = s.borrow_mut().last_mut() {
            scope.imports_unknown_module = true;
        }
    });
}

/// Whether a name nothing declares may still come from a module `use`d here
/// whose source the parse cannot find. Where a loader runs, such a `use` fails
/// by itself.
// Cost: O(s), s = open scopes.
pub(in crate::parser) fn has_unknown_imports() -> bool {
    SCOPES.with(|s| s.borrow().iter().any(|scope| scope.imports_unknown_module))
}

/// Whether a scope open at the parse position binds `name` as a term
/// (a sigilless variable, a constant, a type or an enum value), the entry a
/// `MY::name` lookup finds; a routine (`&name`) is not one (#20166).
// Cost: O(s), s = open scopes.
pub fn binds_term_name(name: &str) -> bool {
    SCOPES.with(|s| {
        s.borrow().iter().any(|scope| {
            scope.has_user_type(name)
                || scope.user_enum_values.contains(name)
                || scope.term_symbols.contains_key(name)
                || scope.imported_value_terms.contains(name)
                || scope.compile_time_constants.contains_key(name)
        })
    })
}

/// The routine names the innermost parse scope declares itself so far: its
/// `sub`/`proto`/`multi` declarations, not the names a `use` registered
/// there. Taken before a `use` registers its exports, it says which of them
/// extend a routine the unit wrote (ADR-17558 §7.19's run-time import).
// Cost: O(u), u = routine names registered in the scope.
pub fn scope_own_routine_names() -> HashSet<String> {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .map(|scope| {
                scope
                    .user_subs
                    .iter()
                    .filter(|name| !scope.imported_functions.contains(*name))
                    .cloned()
                    .collect()
            })
            .unwrap_or_default()
    })
}

/// What the parse's own scope tables say a bareword names.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum DeclaredNameKind {
    /// A class / role / grammar / enum / subset the unit declares, or one a
    /// `use`d module's scan exported.
    Type,
    /// A value term: an enum value, a sigilless term symbol (`constant X`,
    /// `my \x`), or a value term a `use`d module's scan exported.
    Term,
}

/// The kind of symbol `name` is in the parse scopes still open, or `None`. Right
/// after a unit has parsed, those scopes hold the unit's top-level declarations
/// and imports, which is what a bareword in that unit resolved against. The
/// RakuAST conversion asks here for the names a `use` brought in: its own scan
/// of the unit's declarations cannot see a module's exports.
// Cost: O(d), d = number of open parse scopes (a few hash lookups per scope).
pub fn declared_name_kind(name: &str) -> Option<DeclaredNameKind> {
    if name.is_empty() {
        return None;
    }
    SCOPES.with(|s| {
        let scopes = s.borrow();
        for scope in scopes.iter().rev() {
            if scope.has_user_type(name) {
                return Some(DeclaredNameKind::Type);
            }
            if scope.user_enum_values.contains(name)
                || scope.imported_value_terms.contains(name)
                // `Enum::value`: a value of an enum type the scopes know.
                || name.rsplit_once("::").is_some_and(|(owner, value)| {
                    scope.user_enum_types.contains(owner)
                        && scope.user_enum_values.contains(value)
                })
                || scope
                    .term_symbols
                    .get(name)
                    .is_some_and(|b| matches!(b, TermBinding::Value(_)))
            {
                return Some(DeclaredNameKind::Term);
            }
        }
        None
    })
}

pub fn register_user_callable_term_symbol(name: &str) {
    let Some(symbol) = name
        .strip_prefix("term:<")
        .and_then(|s| s.strip_suffix('>'))
    else {
        return;
    };
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current
            .term_symbols
            .insert(symbol.to_string(), TermBinding::Callable(name.to_string()));
    });
}

/// The statement-prefix words a sigilless term may be spelled as: such a term
/// shadows the prefix only where no whitespace follows it (#19364).
// Cost: O(1).
pub fn is_statement_prefix_word(word: &str) -> bool {
    matches!(
        word,
        "lazy" | "eager" | "hyper" | "race" | "sink" | "quietly"
    )
}

/// Resolve an in-scope term symbol from the current input.
/// Returns `(canonical_name, consumed_len)` when the input begins with a declared symbol.
pub fn match_user_declared_term_symbol(input: &str) -> Option<(String, usize, bool)> {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        let mut best: Option<(String, usize, bool)> = None;
        // The scope (counted from the innermost) `best` came from: a same-length
        // match from an OUTER scope never displaces it, so a sigilless `|c` / `\c`
        // parameter shadows an enclosing `sub c`.
        let mut best_depth = 0usize;

        for (depth, scope) in scopes.iter().rev().enumerate() {
            for (symbol, binding) in &scope.term_symbols {
                if !input.starts_with(symbol) {
                    continue;
                }
                let consumed = symbol.len();
                // A trailing `::` makes this a package-qualified name (e.g. the
                // constant alias `G` in `G::c`), not a bare reference to the
                // declared term. Let the qualified-name path handle it.
                if input[consumed..].starts_with("::") {
                    continue;
                }
                // A term spelled like a statement prefix is the prefix where
                // whitespace follows it (`sink 3`), the term otherwise
                // (`sink+1`), as in rakudo (#19364).
                if is_statement_prefix_word(symbol)
                    && input[consumed..].starts_with(char::is_whitespace)
                {
                    continue;
                }
                // For word-like symbols, require identifier boundary.
                if symbol
                    .as_bytes()
                    .last()
                    .copied()
                    .is_some_and(|b| crate::parser::helpers::is_ident_char(Some(b)))
                    && input
                        .as_bytes()
                        .get(consumed)
                        .copied()
                        .is_some_and(|b| crate::parser::helpers::is_ident_char(Some(b)))
                {
                    continue;
                }
                let candidate = match binding {
                    TermBinding::Value(canonical) => (canonical.clone(), consumed, false),
                    TermBinding::Callable(canonical) => (canonical.clone(), consumed, true),
                };
                let replace = match &best {
                    None => true,
                    Some((_, best_len, best_callable)) => {
                        consumed > *best_len
                            || (consumed == *best_len
                                && depth == best_depth
                                && candidate.2
                                && !*best_callable)
                    }
                };
                if replace {
                    best = Some(candidate);
                    best_depth = depth;
                }
            }
        }
        best
    })
}

/// Match a user-declared circumfix operator against the current input.
/// Returns `(full_name, open_len, close_delim)` when input begins with an in-scope
/// `circumfix:<open close>` operator's opening delimiter.
pub fn match_user_declared_circumfix_op(input: &str) -> Option<(String, usize, String)> {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        let mut best: Option<(String, usize, String)> = None;

        for scope in scopes.iter().rev() {
            for name in &scope.circumfix_operator_subs {
                let delims = name
                    .strip_prefix("circumfix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .expect("circumfix operator index contains canonical names");
                // Split into open and close delimiters (space-separated)
                let parts: Vec<&str> = delims.split_whitespace().collect();
                if parts.len() != 2 {
                    continue;
                }
                let open = parts[0];
                let close = parts[1];
                if !input.starts_with(open) {
                    continue;
                }
                let consumed = open.len();
                if best
                    .as_ref()
                    .is_none_or(|(_, best_len, _)| consumed > *best_len)
                {
                    best = Some((name.clone(), consumed, close.to_string()));
                }
            }
        }
        best
    })
}

/// Match a user-declared postcircumfix operator against the current input.
/// Returns `(full_name, open_len, close_delim)` when input begins with an in-scope
/// `postcircumfix:<open close>` operator's opening delimiter.
pub fn match_user_declared_postcircumfix_op(input: &str) -> Option<(String, usize, String)> {
    if !crate::parser::expr::USER_POSTFIX_STARTS.may_start(input) {
        return None;
    }
    SCOPES.with(|s| {
        let scopes = s.borrow();
        let mut best: Option<(String, usize, String)> = None;

        for scope in scopes.iter().rev() {
            for name in &scope.postcircumfix_operator_subs {
                let delims = name
                    .strip_prefix("postcircumfix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .expect("postcircumfix operator index contains canonical names");
                // Split into open and close delimiters (space-separated)
                let parts: Vec<&str> = delims.split_whitespace().collect();
                if parts.len() != 2 {
                    continue;
                }
                let open = parts[0];
                let close = parts[1];
                // `$x<<k>>` and its guillemet spelling is the `{ }` subscript of a quote-words
                // key; rakudo never calls a `postcircumfix:<<< >>>` for it.
                if matches!(open, "<<" | "\u{ab}") || !input.starts_with(open) {
                    continue;
                }
                let consumed = open.len();
                if best
                    .as_ref()
                    .is_none_or(|(_, best_len, _)| consumed > *best_len)
                {
                    best = Some((name.clone(), consumed, close.to_string()));
                }
            }
        }
        best
    })
}

/// Whether `word` is *exactly* the closing delimiter of an in-scope circumfix or
/// postcircumfix operator.
///
/// The unanchored [`is_circumfix_close_delimiter`] cannot be used to vet an
/// identifier: with `circumfix:<foo bar>` in scope it also answers `true` for
/// `barbecue`. This one compares the whole word, so it can be consulted by
/// parsers that have already tokenised an identifier — notably the permissive
/// custom-infix-word matcher, which would otherwise eat the closer of
/// `foo 5 bar` / `α 5 ω` as an infix operator and leave the circumfix unclosed.
pub fn is_circumfix_close_delimiter_word(word: &str) -> bool {
    if word.is_empty() {
        return false;
    }
    SCOPES.with(|s| {
        s.borrow().iter().rev().any(|scope| {
            scope
                .circumfix_operator_subs
                .iter()
                .chain(&scope.postcircumfix_operator_subs)
                .any(|name| {
                    name.strip_prefix("circumfix:<")
                        .or_else(|| name.strip_prefix("postcircumfix:<"))
                        .and_then(|d| d.strip_suffix('>'))
                        .is_some_and(|delims| {
                            let parts: Vec<&str> = delims.split_whitespace().collect();
                            parts.len() == 2 && parts[1] == word
                        })
                })
        })
    })
}

/// Check if the input starts with a registered circumfix or postcircumfix closing delimiter.
/// Used to prevent the postfix operator parser from consuming closing delimiters.
pub fn is_circumfix_close_delimiter(input: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        for scope in scopes.iter().rev() {
            for name in scope
                .circumfix_operator_subs
                .iter()
                .chain(&scope.postcircumfix_operator_subs)
            {
                let delims = if let Some(d) = name
                    .strip_prefix("circumfix:<")
                    .and_then(|s| s.strip_suffix('>'))
                {
                    d
                } else if let Some(d) = name
                    .strip_prefix("postcircumfix:<")
                    .and_then(|s| s.strip_suffix('>'))
                {
                    d
                } else {
                    continue;
                };
                let parts: Vec<&str> = delims.split_whitespace().collect();
                if parts.len() == 2 && input.starts_with(parts[1]) {
                    return true;
                }
            }
        }
        false
    })
}
