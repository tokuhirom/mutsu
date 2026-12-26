use crate::ast::Expr;
use crate::symbol::Symbol;

use super::helpers::literal_str;
use super::interp_args::interp_call_args;
use super::interp_hyper_subscript::try_parse_interp_hyper_subscript;
use super::interp_var::index::parse_postcircumfix_index;
/// Try to parse a postcircumfix call on an interpolated variable: "$var()" or "$var(args)".
/// In Raku, `"$callable(args)"` invokes the callable during interpolation. Only triggers
/// when `(` or `.(` immediately follows the variable (or its index/postcircumfix).
// Cost: O(n), n = length of the calls and subscripts.
pub fn try_parse_interp_call(input: &str, target: Expr) -> (Expr, &str) {
    let (mut target, mut input) = (target, input);
    loop {
        // `"$code.(3)"`: the dot changes nothing.
        let list = input
            .strip_prefix('.')
            .filter(|list| list.starts_with('('))
            .unwrap_or(input);
        let Some((args, after)) = interp_call_args(list) else {
            return (target, input);
        };
        let call = Expr::CallOn {
            target: Box::new(target),
            args,
        };
        // What the call gives is called and subscripted in turn:
        // `"$code()(3)[1]"`.
        (target, input) = interp_subscripts(after, call);
    }
}

/// Try to parse a call on an interpolated self-accessor: `"$.name()"` or `"$.name(args)"`.
/// In Raku `$.name` is `self.name`, so `$.name()` is the same accessor called with explicit
/// (empty) parens and `$.name(args)` passes arguments. Unlike `try_parse_interp_call` (which
/// invokes the *value* of a scalar as a callable via `CallOn`), this rebuilds the accessor as a
/// `MethodCall` on `self` — matching how `$.name(...)` parses outside a string. Only triggers when
/// `(` immediately follows the accessor name.
pub fn try_parse_interp_self_accessor_call<'a>(
    input: &'a str,
    attr_name: &str,
) -> Option<(Expr, &'a str)> {
    let (args, after) = interp_call_args(input)?;
    Some((
        Expr::MethodCall {
            target: Box::new(Expr::BareWord("self".to_string())),
            name: Symbol::intern(attr_name),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        },
        after,
    ))
}

/// Try to parse a method call chain on an interpolated variable: "$var.method()" or "$var.method".
/// Only recognizes simple identifier method names followed by `()` (no args).
/// Try to parse a method call chain on an interpolated variable: "$var.method()" or "$var.method".
/// Supports chained methods: "$var.flip.chars()" — intermediate methods need no parens,
/// but the chain is only interpolated if the LAST method has parens.
/// Also supports methods with arguments: "$var.substr(0,1)".
/// Also supports indirect (quoted) method names: "$var.'method'()" or "$var."method"()".
/// A chain goes on for as long as each link ends in a bracket, so a call may be
/// followed by a subscript or another call: `"$var.lines()[0].uc()"`.
// Cost: O(n) per link, n = chars of the chain.
pub fn try_parse_interp_method_call(input: &str, target: Expr) -> (Expr, &str) {
    let (mut expr, mut rest) = interp_method_link(input, target);
    let mut before = input.len();
    while rest.len() < before {
        before = rest.len();
        (expr, rest) = interp_subscripts(rest, expr);
        (expr, rest) = try_parse_interp_call(rest, expr);
        (expr, rest) = interp_method_link(rest, expr);
    }
    (expr, rest)
}

/// The subscripts right after a call of an interpolated chain. An empty one
/// (`"$var.words()[]"`) is the whole value.
// Cost: O(n), n = chars of the subscripts.
fn interp_subscripts(input: &str, target: Expr) -> (Expr, &str) {
    let zen = ["[]", ".[]", "{}", ".{}", "<>", ".<>"]
        .iter()
        .find_map(|zen| input.strip_prefix(zen));
    match zen {
        Some(after) => (Expr::ZenSlice(Box::new(target)), after),
        None => parse_postcircumfix_index(input, target),
    }
}

/// One run of `.method` calls of [`try_parse_interp_method_call`], with the
/// hyper subscripts before it.
fn interp_method_link(input: &str, target: Expr) -> (Expr, &str) {
    // Hyper postfixes that end in a bracket (`>>.[0]`, `».{$k}`, `>>.<k>`)
    // continue the interpolation, as any bracket-ending postfix does:
    // `"%format{@columns}>>.[HEADER].join(' ')"` (Telemetry's report header).
    let (mut target, mut input) = (target, input);
    while let Some((expr, after)) = try_parse_interp_hyper_subscript(input, &target) {
        (target, input) = (expr, after);
    }
    // A hyper method call (`"@m>>.gist()"`, `"@m».gist()"`) interpolates like
    // a plain one: only with parentheses on the chain's last call.
    if let Some(after_hyper) = input
        .strip_prefix(">>")
        .or_else(|| input.strip_prefix('\u{bb}'))
        && after_hyper.starts_with('.')
        && !after_hyper.starts_with("..")
    {
        let mut hyper = true;
        let (expr, after) = interp_method_chain(after_hyper, target.clone(), &mut hyper);
        if hyper || std::ptr::eq(after, after_hyper) {
            return (target, input);
        }
        return (expr, after);
    }
    // `"$self!name(…)"`: a private method, with parentheses.
    if let Some(name) = input.strip_prefix('!')
        && name.starts_with(crate::parser::helpers::is_raku_identifier_start)
    {
        let end = method_name_len(name);
        if let Some((args, after)) = interp_call_args(&name[end..]) {
            let method = Symbol::intern(&name[..end]);
            let call = chain_call(target, method, args, Some('!'), false, &mut false);
            return interp_method_chain(after, call, &mut false);
        }
    }
    interp_method_chain(input, target, &mut false)
}

/// The length of the method name `text` starts with, which a type may qualify
/// (`"$x.Str::uc()"`).
// Cost: O(n), n = length of the name.
fn method_name_len(text: &str) -> usize {
    let mut end = 0;
    loop {
        end += text[end..]
            .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
            .unwrap_or(text.len() - end);
        match text[end..].strip_prefix("::") {
            Some(part) if part.starts_with(crate::parser::helpers::is_raku_identifier_start) => {
                end += 2;
            }
            _ => return end,
        }
    }
}

/// The method call `name(args)` on `target`; the hyper form when `hyper` is
/// set (the first call of a `>>.` chain), which it then clears.
// Cost: O(1).
fn chain_call(
    target: Expr,
    name: Symbol,
    args: Vec<Expr>,
    modifier: Option<char>,
    quoted: bool,
    hyper: &mut bool,
) -> Expr {
    // A pending paren-less `.&name` of the chain: a call of `&name` with
    // the chain's value as its first argument.
    if modifier == Some('&') {
        return Expr::DynamicMethodCall {
            target: Box::new(target),
            name_expr: Box::new(Expr::CodeVar(name.resolve())),
            args,
            modifier: None,
            quoted: false,
        };
    }
    if std::mem::take(hyper) {
        Expr::HyperMethodCall {
            target: Box::new(target),
            name,
            args,
            modifier,
            quoted,
        }
    } else {
        Expr::MethodCall {
            target: Box::new(target),
            name,
            args,
            modifier,
            quoted,
            sugar: false,
        }
    }
}

/// File the refusal of a quoted method name that no call follows (`"$s.'uc'"`).
// Cost: O(1).
fn refuse_uncalled_quoted_name(rest: &str) {
    if !crate::parser::expr::quoted_method_call_follows(rest) {
        super::interp_error::refuse(
            crate::parser::expr::quoted_method_needs_arguments().or_at(rest),
        );
    }
}

/// The `.method(...)` chain of [`try_parse_interp_method_call`]; `hyper` makes
/// its first call a hyper call.
fn interp_method_chain<'a>(input: &'a str, target: Expr, hyper: &mut bool) -> (Expr, &'a str) {
    let mut expr = target;
    let mut rest = input;
    // Collect chain of .method parts; only commit if chain ends with parens
    // Each entry is (method_name, is_quoted, modifier) where modifier is
    // the meta-method prefix character (^, ?, !) if present.
    let mut chain: Vec<(String, bool, Option<char>)> = Vec::new();
    let mut chain_rest = rest;
    while let Some(after_dot) = chain_rest.strip_prefix('.') {
        if after_dot.is_empty() {
            break;
        }
        // Call-as-sub postfix: ".&name(args)" invokes `&name` with the chain's
        // current value as the first (invocant) argument — `"$needle.&mööse()"`
        // is `has-word`'s own idiom for interpolating a helper sub's result.
        // Only the parenthesized form commits (matching every other `.method`
        // case here); a paren-less `.&name` is left as literal text, same as
        // rakudo's own string interpolation.
        if let Some(after_amp) = after_dot.strip_prefix('&') {
            let starts_name = after_amp
                .chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_');
            if starts_name {
                let end = after_amp
                    .find(|c: char| !c.is_alphanumeric() && c != '_' && c != '-')
                    .unwrap_or(after_amp.len());
                let name = &after_amp[..end];
                let after_name = &after_amp[end..];
                if after_name.starts_with('(') {
                    if let Some((args, after_parens)) = interp_call_args(after_name) {
                        // Flush any pending paren-less `.method` entries collected
                        // before this one (e.g. `.uc.&mööse()`) as zero-arg calls.
                        for (pending_name, quoted, modifier) in chain.drain(..) {
                            expr = chain_call(
                                expr,
                                Symbol::intern(&pending_name),
                                vec![],
                                modifier,
                                quoted,
                                hyper,
                            );
                        }
                        expr = Expr::DynamicMethodCall {
                            target: Box::new(expr),
                            name_expr: Box::new(Expr::CodeVar(name.to_string())),
                            args,
                            modifier: None,
                            quoted: false,
                        };
                        rest = after_parens;
                        chain_rest = after_parens;
                        continue;
                    }
                } else {
                    // A paren-less `.&name` commits only with a later
                    // parenthesized call (`"$v.&p.subst('a', 'b')"`), as a
                    // paren-less `.method` does.
                    chain.push((name.to_string(), false, Some('&')));
                    chain_rest = after_name;
                    continue;
                }
            } else if after_amp.starts_with(['{', '('])
                // `"$v.&{ $_ + 1 }()"`, `"$v.&(&f)()"`: a call of the code
                // written there.
                && let Ok((after_code, code)) = crate::parser::primary::primary(after_dot)
                && let Some((args, after_parens)) = interp_call_args(after_code)
            {
                for (pending_name, quoted, modifier) in chain.drain(..) {
                    expr = chain_call(
                        expr,
                        Symbol::intern(&pending_name),
                        vec![],
                        modifier,
                        quoted,
                        hyper,
                    );
                }
                expr = Expr::DynamicMethodCall {
                    target: Box::new(expr),
                    name_expr: Box::new(code),
                    args,
                    modifier: None,
                    quoted: false,
                };
                rest = after_parens;
                chain_rest = after_parens;
                continue;
            }
            break;
        }
        // The prefixes of a call: .^name() .?name() .*name() .+name()
        let (method_prefix, after_prefix) = match after_dot.strip_prefix(['^', '?', '*', '+']) {
            Some(stripped) => (after_dot.chars().next(), stripped),
            None => (None, after_dot),
        };
        let after_dot = after_prefix;
        if after_dot.is_empty() {
            break;
        }
        // Check for quoted method name: .'method'() or ."method"()
        let (method_name, after_name, is_quoted) = if let Some(after_q) =
            after_dot.strip_prefix('\'')
        {
            if let Some(end) = after_q.find('\'') {
                let name = &after_q[..end];
                let rest = &after_q[end + 1..];
                refuse_uncalled_quoted_name(rest);
                (name, rest, true)
            } else {
                // rakudo reads a quoted method name here whatever follows.
                super::interp_error::refuse(crate::parser::primary::container::fail_goal_error_at(
                    "single quotes",
                    "\"'\"",
                    Some(after_dot),
                ));
                break;
            }
        } else if let Some(after_q) = after_dot.strip_prefix('\u{201C}') {
            // Unicode left double quote
            if let Some(end) = after_q.find('\u{201D}') {
                let name = &after_q[..end];
                let rest = &after_q[end + '\u{201D}'.len_utf8()..];
                (name, rest, true)
            } else {
                break;
            }
        } else if let Some(after_q) = after_dot.strip_prefix('"') {
            if let Some(end) = after_q.find('"') {
                let name = &after_q[..end];
                // `$x."some text"`: rakudo reads no method name here.
                if name.contains(char::is_whitespace) {
                    break;
                }
                let rest = &after_q[end + 1..];
                refuse_uncalled_quoted_name(rest);
                (name, rest, true)
            } else {
                break;
            }
        } else {
            let first = after_dot.as_bytes()[0];
            if !(first.is_ascii_alphabetic() || first == b'_') {
                break;
            }
            let end = method_name_len(after_dot);
            (&after_dot[..end], &after_dot[end..], false)
        };
        chain.push((method_name.to_string(), is_quoted, method_prefix));
        // Check if followed by (...) — parse args
        if after_name.starts_with('(') {
            if let Some((mut last_args, after_parens)) = interp_call_args(after_name) {
                // Build the full chain
                for (i, (name, quoted, modifier)) in chain.iter().enumerate() {
                    let args = if i == chain.len() - 1 {
                        std::mem::take(&mut last_args)
                    } else {
                        vec![]
                    };
                    expr = chain_call(expr, Symbol::intern(name), args, *modifier, *quoted, hyper);
                }
                rest = after_parens;
                chain.clear();
                // Continue looking for more chained method calls after parens
                // e.g., "$var.absolute().raku()" should parse both methods
                chain_rest = after_parens;
                continue;
            }
            break;
        }
        // A dotted subscript ends the chain in a bracket too:
        // "$obj.words.[0]". Without the dot ("$file.txt[0]") rakudo leaves the
        // text after the variable literal.
        if after_name.starts_with('.') {
            let mut called = expr.clone();
            let mut pending_hyper = *hyper;
            for (name, quoted, modifier) in &chain {
                called = chain_call(
                    called,
                    Symbol::intern(name),
                    vec![],
                    *modifier,
                    *quoted,
                    &mut pending_hyper,
                );
            }
            let (subscripted, after) = interp_subscripts(after_name, called);
            let (subscripted, after) = try_parse_interp_call(after, subscripted);
            if after.len() < after_name.len() {
                (expr, rest, chain_rest) = (subscripted, after, after);
                *hyper = pending_hyper;
                chain.clear();
                continue;
            }
        }
        chain_rest = after_name;
    }
    (expr, rest)
}

/// Parse shell-word content from `<<...>>` or `«...»` subscripts.
/// Handles variable interpolation ($var) and bare words.
pub fn parse_shell_words_index(content: &str) -> Expr {
    let trimmed = content.trim();
    // Check for variable interpolation ($var)
    if let Some(var_name) = trimmed.strip_prefix('$')
        && !var_name.is_empty()
        && var_name
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
    {
        return Expr::Var(var_name.to_string());
    }
    // Otherwise treat as literal string key
    Expr::Literal(literal_str(trimmed.to_string()))
}

/// The compile error of an interpolated variable whose `<` subscript nothing
/// closes (`"%h<a"`).
// Cost: O(n), n = length of the name and of the text up to the closer.
pub fn unclosed_angle_index(rest: &str) -> Option<crate::parser::PError> {
    let after_sigil = rest.strip_prefix(['$', '@', '%'])?;
    let index = after_sigil.trim_start_matches(|c: char| c.is_alphanumeric() || "_-".contains(c));
    if index.len() == after_sigil.len() {
        return None;
    }
    super::interp_error::unclosed_words(index)
}
