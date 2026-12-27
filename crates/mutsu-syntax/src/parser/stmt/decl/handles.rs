use super::super::super::expr::expression;
use super::super::super::helpers::ws;
use super::super::super::parse_result::{PError, PResult, take_while1};
use super::super::ident;
use crate::ast::HandleSpec;
use crate::parser::fat_arrow::FatArrow;

/// Parse a single handle spec item (colon-pair, word list, regex, wildcard, etc.)
fn parse_single_handle_spec<'a>(input: &'a str, specs: &mut Vec<HandleSpec>) -> PResult<'a, ()> {
    let r = input;
    if r.starts_with('<') {
        return parse_handle_word_list(r, specs);
    }
    // A variable holding the names inside the parentheses: `handles(@PathAPI)`
    // (HTML::Canvas), the parenthesised spelling of `handles @PathAPI`.
    if r.starts_with(['$', '@', '%']) {
        let (rest, expr) = expression(r)?;
        specs.push(HandleSpec::Expr(Box::new(expr)));
        return Ok((rest, ()));
    }
    // Capture slips in a parenthesized list, e.g. `|SomeType.methods`.
    // The slip itself is only syntax here; declaration composition expands the
    // resulting value into individual method names.
    if let Some(after_slip) = r.strip_prefix('|') {
        let (rest, expr) = expression(after_slip)?;
        specs.push(HandleSpec::Expr(Box::new(expr)));
        return Ok((rest, ()));
    }
    // Quoted method name inside a parenthesized list: `handles('title', "author")`.
    if r.starts_with('\'') || r.starts_with('"') {
        let quote = r.as_bytes()[0] as char;
        let after_open = &r[1..];
        let end = after_open
            .find(quote)
            .ok_or_else(|| PError::expected("closing quote in handles"))?;
        let exposed = after_open[..end].to_string();
        let after_name = &after_open[end + 1..];
        let (after_name, _) = ws(after_name)?;
        if let Some(after_arrow) = after_name.after_fat_arrow() {
            let (after_arrow, _) = ws(after_arrow)?;
            let (rest, target) = if after_arrow.starts_with('\'') || after_arrow.starts_with('"') {
                let quote = after_arrow.as_bytes()[0] as char;
                let after_quote = &after_arrow[1..];
                let end = after_quote
                    .find(quote)
                    .ok_or_else(|| PError::expected("closing quote in handles pair"))?;
                (&after_quote[end + 1..], after_quote[..end].to_string())
            } else {
                let (rest, target) = take_while1(after_arrow, |c: char| {
                    c.is_alphanumeric() || c == '_' || c == '-'
                })?;
                (rest, target.to_string())
            };
            specs.push(HandleSpec::Rename { exposed, target });
            return Ok((rest, ()));
        }
        specs.push(HandleSpec::Name(exposed));
        return Ok((after_name, ()));
    }
    // Colon-pair: :exposed<target> or :exposed('target')
    if let Some(after_colon) = r.strip_prefix(':') {
        let (after_name, name) = take_while1(after_colon, |c: char| {
            c.is_alphanumeric() || c == '_' || c == '-'
        })?;
        if let Some(after_angle) = after_name.strip_prefix('<') {
            // :name<target>
            let end = after_angle
                .find('>')
                .ok_or_else(|| PError::expected("closing > in handles pair"))?;
            let target = after_angle[..end].to_string();
            specs.push(HandleSpec::Rename {
                exposed: name.to_string(),
                target,
            });
            return Ok((&after_angle[end + 1..], ()));
        } else if let Some(after_paren) = after_name.strip_prefix('(') {
            // :name('target')
            let after_paren = after_paren.trim_start();
            if after_paren.starts_with('\'') || after_paren.starts_with('"') {
                let quote = after_paren.as_bytes()[0] as char;
                let after_quote = &after_paren[1..];
                let end = after_quote
                    .find(quote)
                    .ok_or_else(|| PError::expected("closing quote in handles pair"))?;
                let target = after_quote[..end].to_string();
                let after_close_quote = &after_quote[end + 1..];
                let after_close_quote = after_close_quote.trim_start();
                let after_close_paren = after_close_quote
                    .strip_prefix(')')
                    .ok_or_else(|| PError::expected("closing ) in handles pair"))?;
                specs.push(HandleSpec::Rename {
                    exposed: name.to_string(),
                    target,
                });
                return Ok((after_close_paren, ()));
            }
        }
        return Err(PError::expected("handles pair value after colon-pair name"));
    }
    // Fat-arrow pair: `exposed => 'target'` / `exposed => target`
    // (`handles (dog_name => 'name')` — rename delegation, Rakudo syntax).
    if names_pair(r) {
        return parse_pair_spec(r, specs);
    }
    // A bare identifier names a type (`handles (Str, "foo")`), or else a
    // method: `handles(title, author)`.
    let (after_name, name) = type_or_method_name(r)?;
    specs.push(type_or_method_spec(name));
    Ok((after_name, ()))
}

/// Parse handle specifications after the `handles` keyword.
pub(in crate::parser) fn parse_handle_specs<'a>(
    input: &'a str,
    specs: &mut Vec<HandleSpec>,
    rest_out: &mut &'a str,
) -> Result<(), PError> {
    let r = input;
    if let Some(after_slip) = r.strip_prefix('|') {
        let (rest, expr) = expression(after_slip)?;
        specs.push(HandleSpec::Expr(Box::new(expr)));
        *rest_out = rest;
    } else if names_pair(r) {
        // `handles top => 'tail'`: one rename.
        (*rest_out, ()) = parse_pair_spec(r, specs)?;
    } else if r.starts_with(['$', '@', '%']) {
        // A variable holding the names: `handles @coercers` (Config::BINDish
        // fills `our @coercers` in a BEGIN block). Not an assignment expression:
        // `handles @names = Class.new` initializes the attribute.
        let (rest, expr) = crate::parser::expr::expression_no_assign(r)?;
        specs.push(HandleSpec::Expr(Box::new(expr)));
        *rest_out = rest;
    } else if r.starts_with('«') || r.starts_with("<<") {
        // An interpolating word list, whose colon pairs are renames:
        // `handles«fg bg :bg-pattern<pattern>»` (Vikna's `Vikna::Widget`).
        // Composition expands its words and pairs (`expand_handle_specs`).
        let (rest, expr) = crate::parser::primary::primary(r)?;
        specs.push(HandleSpec::Expr(Box::new(expr)));
        *rest_out = rest;
    } else if r.starts_with('<') {
        let (rest, ()) = parse_handle_word_list(r, specs)?;
        *rest_out = rest;
    } else if let Some(after_stars) = r.strip_prefix("**") {
        // HyperWhatever: `has $.obj handles **` (Inline::Lua, GPGME). Rakudo
        // installs a fallback that forwards every otherwise-unknown method
        // without first asking the delegate whether it `.can` it; mutsu's
        // wildcard fallback never asks, so both spellings share it.
        specs.push(HandleSpec::Wildcard);
        *rest_out = after_stars;
    } else if let Some(after_star) = r.strip_prefix('*') {
        // Wildcard: *
        specs.push(HandleSpec::Wildcard);
        *rest_out = after_star;
    } else if let Some(after_slash) = r.strip_prefix('/') {
        // Regex: /pattern/
        // Scan with the regex-literal scanner so `\/`, quoted strings and
        // character classes containing `/` do not end the pattern early.
        let (pattern, rest) =
            crate::parser::primary::regex::scan_to_delim(after_slash, '/', '/', false)
                .ok_or_else(|| PError::expected("closing / in handles regex"))?;
        specs.push(HandleSpec::Regex(pattern.to_string()));
        *rest_out = rest;
    } else if let Some(after_paren) = r.strip_prefix('(') {
        // Parenthesized list: (:name<target>, :name2('target2'))
        let mut cursor = after_paren;
        loop {
            let (r_ws, _) = ws(cursor)?;
            cursor = r_ws;
            if let Some(r_end) = cursor.strip_prefix(')') {
                *rest_out = r_end;
                break;
            }
            // Skip commas
            if let Some(after_comma) = cursor.strip_prefix(',') {
                let (r_ws, _) = ws(after_comma)?;
                cursor = r_ws;
                continue;
            }
            let (after_spec, _) = parse_single_handle_spec(cursor, specs)?;
            cursor = after_spec;
        }
    } else if r.starts_with(':') {
        // Single colon-pair: :exposed<target>
        let (after_spec, _) = parse_single_handle_spec(r, specs)?;
        *rest_out = after_spec;
    } else if r.starts_with('\'') || r.starts_with('"') {
        // Quoted string: 'method' or "method"
        let quote = r.as_bytes()[0] as char;
        let after_open = &r[1..];
        let end = after_open
            .find(quote)
            .ok_or_else(|| PError::expected("closing quote in handles"))?;
        let method_name = &after_open[..end];
        specs.push(HandleSpec::Name(method_name.to_string()));
        *rest_out = &after_open[end + 1..];
    } else if quote_construct(r).is_some() {
        // A quote construct: `handles q[aie]`.
        let (rest, term) = crate::parser::primary::primary(r)?;
        let specs_of = handle_specs_from_term(&term)
            .ok_or_else(|| PError::expected("method names in handles quote"))?;
        specs.extend(specs_of);
        *rest_out = rest;
    } else if r.starts_with(['[', '{', '‘', '‚', '“', '„', '｢']) || regex_quote(r) {
        // Any other term: `handles ['b', 'c']`, `handles { b => 'c' }`,
        // `handles ‘b’`, `handles rx/a/` (#22962). Static names when the term
        // spells them, otherwise the value composition reads.
        let (rest, term) = crate::parser::primary::primary(r)?;
        match handle_specs_from_term(&term) {
            Some(names) => specs.extend(names),
            None => specs.push(HandleSpec::Expr(Box::new(term))),
        }
        *rest_out = rest;
    } else {
        // Bare identifier: a type name, or else a method name
        let (r_name, name) = type_or_method_name(r)?;
        specs.push(type_or_method_spec(name));
        *rest_out = r_name;
    }
    Ok(())
}

/// The spec of a bare name: composition evaluates it in the declaring scope,
/// which says whether it is a type (`handles Str`) or no known term, and so a
/// method's name.
// Cost: O(1).
fn type_or_method_spec(name: String) -> HandleSpec {
    HandleSpec::Expr(Box::new(crate::ast::Expr::BareWord(name)))
}

/// A bare name of a `handles` clause, with its `::` qualification
/// (`handles IO::Path`).
// Cost: O(k), k = length of the name.
fn type_or_method_name(input: &str) -> PResult<'_, String> {
    let (mut rest, mut name) = ident(input)?;
    while let Some(after) = rest.strip_prefix("::")
        && let Ok((after, part)) = ident(after)
    {
        name.push_str("::");
        name.push_str(&part);
        rest = after;
    }
    Ok((rest, name))
}

/// Whether `input` starts with `IDENTIFIER =>`.
// Cost: O(k), k = length of the identifier and the space after it.
fn names_pair(input: &str) -> bool {
    ident(input)
        .and_then(|(rest, _)| ws(rest))
        .is_ok_and(|(rest, _)| rest.starts_with_fat_arrow())
}

/// `exposed => target`: a rename when the target is written as a name or a
/// constant string, otherwise the pair the composition evaluates.
fn parse_pair_spec<'a>(input: &'a str, specs: &mut Vec<HandleSpec>) -> PResult<'a, ()> {
    let (rest, pair) = crate::parser::expr::expression_no_assign(input)?;
    match handle_specs_from_term(&pair) {
        Some(names) => specs.extend(names),
        None => specs.push(HandleSpec::Expr(Box::new(pair))),
    }
    Ok((rest, ()))
}

/// Whether `input` starts with an `rx` regex quote (`rx/a/`, `rx{a}`).
// Cost: O(1).
fn regex_quote(input: &str) -> bool {
    input
        .strip_prefix("rx")
        .is_some_and(|after| after.starts_with(['/', '{', '[', '<', '!', '|']))
}

/// Whether `input` starts with a single-string quote construct (`q[...]`,
/// `qq{...}`, `Q<...>`): the quote word, then its opening delimiter.
// Cost: O(1).
fn quote_construct(input: &str) -> Option<()> {
    // Longest spelling first: `qw<a b>` (Do123) must not stop at `q`.
    let word = ["qqww", "qqw", "qww", "qw", "qq", "q", "Q"]
        .into_iter()
        .find(|w| input.starts_with(w))?;
    let after = &input[word.len()..];
    after
        .starts_with(|c: char| !c.is_alphanumeric() && !c.is_whitespace() && c != '_' && c != '-')
        .then_some(())
}

// Cost: O(n), n = word-list source bytes.
fn parse_handle_word_list<'a>(input: &'a str, specs: &mut Vec<HandleSpec>) -> PResult<'a, ()> {
    let (rest, term) = crate::parser::primary::angle_list(input)?;
    let names = handle_specs_from_term(&term)
        .ok_or_else(|| PError::expected("method names in handles word list"))?;
    specs.extend(names);
    Ok((rest, ()))
}

/// The written term of one `handles` clause that spans `input` up to `rest`,
/// when reading it as a term rebuilds exactly the clause's `specs`; `None`
/// for a spelling the term does not capture.
// Cost: O(n), n = length of the clause.
pub(in crate::parser) fn handles_clause_term(
    input: &str,
    rest: &str,
    specs: &[HandleSpec],
) -> Option<crate::ast::Expr> {
    let (after, term) = if names_pair(input) {
        crate::parser::expr::expression_no_assign(input).ok()?
    } else {
        crate::parser::primary::primary(input).ok()?
    };
    // `primary` may or may not consume the whitespace after the term; the
    // clause's own end is where the spec parse stopped.
    if after.trim_start().len() != rest.trim_start().len() {
        return None;
    }
    // A clause kept as one dynamic term (`handles %(:b<c>)`, `handles
    // «b c»`) is that term.
    if let [HandleSpec::Expr(kept)] = specs
        && format!("{kept:?}") == format!("{term:?}")
    {
        return Some(term);
    }
    let rebuilt = match &term {
        crate::ast::Expr::RegexLiteral { .. } => {
            let after_open = input.strip_prefix('/')?;
            let (pattern, _) =
                crate::parser::primary::regex::scan_to_delim(after_open, '/', '/', false)?;
            vec![HandleSpec::Regex(pattern.to_string())]
        }
        _ => match handle_specs_from_term(&term) {
            Some(rebuilt) => rebuilt,
            // A type name (`handles Any`, #22962) names the type's methods.
            None => {
                return match specs {
                    [HandleSpec::Expr(name)] if matches!(**name, crate::ast::Expr::BareWord(_)) => {
                        Some((**name).clone())
                    }
                    _ => None,
                };
            }
        },
    };
    let same = rebuilt.len() == specs.len()
        && rebuilt.iter().zip(specs).all(|(a, b)| match (a, b) {
            (HandleSpec::Name(x), HandleSpec::Name(y)) => x == y,
            (
                HandleSpec::Rename {
                    exposed: a,
                    target: b,
                },
                HandleSpec::Rename {
                    exposed: c,
                    target: d,
                },
            ) => a == c && b == d,
            (HandleSpec::Regex(a), HandleSpec::Regex(b)) => a == b,
            (HandleSpec::Wildcard, HandleSpec::Wildcard) => true,
            (HandleSpec::Expr(a), HandleSpec::Expr(b)) => format!("{a:?}") == format!("{b:?}"),
            _ => false,
        });
    same.then_some(term)
}

/// The specs a `handles` term names, flattening nested positional lists.
/// Spelled quote words and parentheses retain their original AST alongside
/// these static names, so the parser and RakuAST lowering share one rule.
// Cost: O(n), n = size of the term.
pub fn handle_specs_from_term(term: &crate::ast::Expr) -> Option<Vec<HandleSpec>> {
    use crate::ast_visit::Visit;
    let mut collector = HandleTerms {
        specs: Vec::new(),
        depth: 0,
        valid: true,
    };
    collector.visit_expr(term);
    collector.valid.then_some(collector.specs)
}

struct HandleTerms {
    specs: Vec<HandleSpec>,
    depth: usize,
    valid: bool,
}

impl<'ast> crate::ast_visit::Visit<'ast> for HandleTerms {
    fn visit_expr(&mut self, term: &'ast crate::ast::Expr) {
        use crate::ast::Expr;
        // RakuAST can construct a deeper list than the source parser allows.
        // Refuse it with the caller's catchable parse/lowering error rather
        // than overflowing the Rust stack.
        if !self.valid || self.depth >= 128 {
            self.valid = false;
            return;
        }
        self.depth += 1;
        let term = match term.peel_parens() {
            Expr::PositionalPair(inner) => inner.peel_parens(),
            other => other,
        };
        match term {
            Expr::ArrayLiteral(_) => crate::ast_visit::walk_expr(self, term),
            // A `qw<...>` / `qqw<...>` quote is a typed word-list node: its
            // words name methods exactly like an `<...>` list (Do123's
            // `has $.timeline handles qw<add edit ...>`).
            Expr::Ast(node)
                if matches!(node.as_ref(), crate::ast::parsed::ParsedExpr::WordList(_)) =>
            {
                crate::ast_visit::walk_expr(self, term)
            }
            Expr::Whatever if self.depth == 1 => self.specs.push(HandleSpec::Wildcard),
            Expr::BareWord(name) => self.specs.push(type_or_method_spec(name.clone())),
            Expr::Literal(value) => {
                if let Some(name) = handle_method_name(value) {
                    self.specs.push(HandleSpec::Name(name));
                } else {
                    self.valid = false;
                }
            }
            Expr::Binary {
                left,
                op: crate::token_kind::TokenKind::FatArrow,
                right,
                ..
            } => {
                let exposed = match left.as_ref() {
                    Expr::BareWord(name) => Some(name.clone()),
                    Expr::Literal(value) => handle_method_name(value),
                    _ => None,
                };
                let target = match right.peel_parens() {
                    Expr::Literal(value) => handle_method_name(value),
                    Expr::BareWord(name) => Some(name.clone()),
                    _ => None,
                };
                if let (Some(exposed), Some(target)) = (exposed, target) {
                    self.specs.push(HandleSpec::Rename { exposed, target });
                } else {
                    self.valid = false;
                }
            }
            Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                expr,
                ..
            } if self.depth == 2 => self
                .specs
                .push(HandleSpec::Expr(Box::new((**expr).clone()))),
            // These are existing dynamic handles forms. Quote-word lists
            // above become static names and never enter runtime evaluation.
            Expr::Var(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::MethodCall { .. }
            | Expr::Call { .. }
                if self.depth == 1 =>
            {
                self.specs.push(HandleSpec::Expr(Box::new(term.clone())))
            }
            Expr::RegexLiteral { value, .. } if self.depth == 1 => {
                if value.is_plain() {
                    self.specs
                        .push(HandleSpec::Regex(value.pattern().to_string()));
                } else {
                    self.valid = false;
                }
            }
            _ => self.valid = false,
        }
        self.depth -= 1;
    }
}

fn handle_method_name(value: &crate::ast::Literal) -> Option<String> {
    match value.view() {
        crate::ast::LitView::Str(name) => Some(name.to_string()),
        // Numeric quote words are Str allomorphs: keep their written name rather
        // than the numeric component (for example, `<1e2>` names `1e2`).
        crate::ast::LitView::Allomorph { text } => Some(text.to_string()),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::Expr;

    #[test]
    fn nested_handle_lists_produce_static_names() {
        let term = Expr::ArrayLiteral(vec![
            Expr::Literal(crate::ast::Literal::str("keys".to_string())),
            Expr::ArrayLiteral(vec![Expr::Literal(crate::ast::Literal::str(
                "Bool".to_string(),
            ))]),
        ]);
        let specs = handle_specs_from_term(&term).expect("static nested list");
        assert!(
            matches!(&specs[..], [HandleSpec::Name(a), HandleSpec::Name(b)] if a == "keys" && b == "Bool")
        );
    }

    #[test]
    fn excessively_nested_handle_lists_are_refused() {
        let mut term = Expr::Literal(crate::ast::Literal::str("keys".to_string()));
        for _ in 0..129 {
            term = Expr::ArrayLiteral(vec![term]);
        }
        assert!(handle_specs_from_term(&term).is_none());
    }

    #[test]
    fn nested_lists_do_not_introduce_dynamic_evaluation() {
        let term = Expr::ArrayLiteral(vec![Expr::ArrayLiteral(vec![Expr::Var(
            "names".to_string(),
        )])]);
        assert!(handle_specs_from_term(&term).is_none());
    }
}
