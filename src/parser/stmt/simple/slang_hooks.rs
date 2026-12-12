//! Production hooks (ADR-15762 §2.1): a slang's new `statement-control:sym<...>`
//! token is tried where the Rust parser starts a statement, ahead of the
//! built-in statement parsers, by running the token and its action on the slang
//! host. The node the action attached is lowered here and stands for the
//! statement.
//!
//! The registry is unit state like [`mod@super::slang_modes`]: reset at parse
//! start, snapshotted around a nested module scan, and filled only on the real
//! parse.

use super::*;
use crate::slang_link::SlangHost;
use crate::value::Value;
use std::cell::RefCell;
use std::rc::Rc;

/// One hookable production a slang added.
#[derive(Clone, Debug)]
pub(crate) struct HookRule {
    /// The token's name as the slang wrote it: `statement-control:sym<twice>`.
    pub(crate) rule: String,
    /// The literal the token must start with, read from its source, so that the
    /// host is asked only where the production can match.
    prefix: Option<String>,
    /// The characters the token can start with, when its source is an
    /// alternation of quoted literals (`'->' | 'λ'`): a coarser prefilter for
    /// a token with no single leading literal. `None`: any character may.
    first_chars: Option<Vec<char>>,
}

#[derive(Clone, Default)]
pub(in crate::parser) struct SlangHooks {
    rules: Vec<HookRule>,
    host: Option<Rc<SlangHost>>,
    /// Core actions the slang's actions role overrides (`INFIX-EXPR`).
    actions: Vec<String>,
    /// The module whose `use` activated the slang: the overrides apply to what
    /// follows that statement.
    activator: Option<String>,
    /// Core productions a slang's grammar role wraps with a method of the same
    /// name (`statementlist`, ADR-16888).
    wrappers: Vec<String>,
    /// Every slang `use` in force, in activation order: what `$?LANG` names
    /// (`slang_lang`).
    activations: Vec<super::slang_lang::SlangUseSpec>,
}

/// What one hook attempt at a position answered: the length of the text left
/// after the production and its node, `None` when no candidate matched.
type HookMemoEntry = Option<(usize, Value)>;

thread_local! {
    static HOOKS: RefCell<SlangHooks> = RefCell::new(SlangHooks::default());
    /// The per-unit `position -> answer` table of ADR-15762 section 2.8: a hook
    /// answer is a pure function of the category list, the position and the
    /// grammar state, and backtracking asks the same position many times (a
    /// slang production nested in another's block is parsed again by every
    /// enclosing attempt, so without it the cost is exponential in the nesting).
    /// Keyed by the address and length of the input; cleared whenever the
    /// registry changes.
    static HOOK_MEMO: RefCell<std::collections::HashMap<(usize, usize, usize, u64), HookMemoEntry>> =
        RefCell::new(std::collections::HashMap::new());
    /// Set by the back-call that parses the core `<statementlist>` for a
    /// wrapper, and taken by the list parse it starts: that one list is not
    /// wrapped again (the wrapper's own delegation, as `callsame` skips the
    /// method it is in), the lists nested in it are.
    static WRAPPER_BACK_CALL: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Whether `name` is a core production a slang may wrap with a grammar-role
/// method of that name (ADR-16888 §2.1).
// Cost: O(1).
pub(crate) fn slang_wrapper_rule(name: &str) -> bool {
    matches!(name, "statementlist")
}

/// Whether `name` is a core production a slang's grammar role may override
/// with a method that delegates back to the core one (`$grammar.HOW.find_method`
/// answers the shim): `statementlist`, which the parser also hands to the host
/// ([`slang_wrapper_rule`]), and the productions only a slang's own tokens
/// call, whose override runs when such a token does (`arglist`, `block`, the
/// `circumfix` forms). The Rust parser's own uses of those never see the
/// override, as the override only sets dynamics the slang's tokens read.
// Cost: O(1).
pub(crate) fn slang_host_wrapped_rule(name: &str) -> bool {
    slang_wrapper_rule(name)
        || matches!(
            name,
            "arglist"
                | "block"
                | "circumfix:sym<( )>"
                | "circumfix:sym<[ ]>"
                | "circumfix:sym<{ }>"
        )
}

/// Register the wrapper of the core production `name`.
// Cost: O(k), k = registered wrappers.
pub(in crate::parser) fn register_wrapper(name: &str) {
    clear_hook_memo();
    HOOKS.with(|h| {
        let mut hooks = h.borrow_mut();
        if !hooks.wrappers.iter().any(|w| w == name) {
            hooks.wrappers.push(name.to_string());
        }
    });
}

/// The category and symbol of a hookable token name (`statement-control:sym<x>`,
/// also spelled with an underscore), or `None` for any other rule.
// Cost: O(n), n = name length.
pub(crate) fn slang_hook_rule(name: &str) -> Option<&'static str> {
    // A lexeme token the core grammar consults with no candidates of its own
    // (rakudo's `sigilless-variable` never matches): only the end of its match
    // matters, no action builds a node.
    match name {
        "sigilless-variable" => return Some("sigilless-variable"),
        "pointy-block-starter" => return Some("pointy-block-starter"),
        _ => {}
    }
    let (category, rest) = name.split_once(":sym<")?;
    rest.strip_suffix('>')?;
    match category {
        "statement-control" | "statement_control" => Some("statement-control"),
        "routine-declarator" | "routine_declarator" => Some("routine-declarator"),
        "scope-declarator" | "scope_declarator" => Some("scope-declarator"),
        "statement-prefix" | "statement_prefix" => Some("statement-prefix"),
        // Only a candidate that parses its own body; one that calls the core
        // `<package_def>` is ADR-0091's keyword alias instead (ADR-17741 §2.1).
        "package-declarator" | "package_declarator" => Some("package-declarator"),
        // A trait a slang adds (OO::Plugin's `trait_mod:sym<for>`); rakudo's
        // RakuAST grammar spells this category with an underscore.
        "trait_mod" | "trait-mod" => Some("trait-mod"),
        "term" => Some("term"),
        "value" => Some("value"),
        "number" => Some("number"),
        _ => None,
    }
}

/// Whether `name` is a lexeme token a slang may override whose match alone
/// matters to the parser: `sigilless-variable`, which rakudo's
/// `variable-declarator` tries for a name with no sigil (Slang::Nogil,
/// Slang::Emoji), and `pointy-block-starter`, which opens a pointy block
/// (Slang::Lambda's `λ`). The host answers where it ends, not a node.
// Cost: O(1).
pub(crate) fn slang_lexeme_rule(name: &str) -> bool {
    matches!(name, "sigilless-variable" | "pointy-block-starter")
}

/// How `input` starts a pointy block: whether it is the read-write form and
/// the byte length of the starter. Beyond the built-in `<->` and `->`, a
/// slang's `pointy-block-starter` token (Slang::Lambda's `λ`) runs on the slang
/// host, which answers where its match ends. As in rakudo, only `<->` is the
/// read-write form.
// Cost: O(1) for the built-ins and with no slang token; otherwise O(r), r =
// registered hook rules, plus the host's run where the token's first
// characters admit `input`.
pub(crate) fn pointy_starter(input: &str) -> Result<Option<(bool, usize)>, PError> {
    if input.starts_with("<->") {
        return Ok(Some((true, 3)));
    }
    if input.starts_with("->") {
        return Ok(Some((false, 2)));
    }
    // Every term position asks: with no slang token, answer at once, ahead of
    // the memo table.
    let any = HOOKS.with(|h| {
        h.borrow()
            .rules
            .iter()
            .any(|r| r.rule == "pointy-block-starter")
    });
    if !any {
        return Ok(None);
    }
    match run_category(&["pointy-block-starter"], input) {
        None => Ok(None),
        Some(Ok((rest, _))) => {
            let len = input.len() - rest.len();
            Ok((len > 0).then(|| (&input[..len] == "<->", len)))
        }
        Some(Err(e)) => Err(e),
    }
}

/// The characters a token body written as an alternation of quoted literals
/// (`:ratchet '->' | '→' | 'λ'`) can start with, or `None` when it is anything
/// else. Only a prefilter: the token itself still decides on the host.
// Cost: O(n), n = body length.
fn alternation_first_chars(body: &str) -> Option<Vec<char>> {
    // The regex source carries its adverbs (`:ratchet` for a token).
    let body = body.trim();
    let body = body.strip_prefix(":ratchet").unwrap_or(body);
    let mut chars = Vec::new();
    for alt in body.split('|') {
        let alt = alt.trim();
        let quote = alt.chars().next().filter(|c| matches!(c, '\'' | '"'))?;
        let inner = alt.strip_prefix(quote)?.strip_suffix(quote)?;
        if inner.contains(quote) || inner.contains('\\') {
            return None;
        }
        let first = inner.chars().next()?;
        if !chars.contains(&first) {
            chars.push(first);
        }
    }
    (!chars.is_empty()).then_some(chars)
}

/// Whether `name` is a core action a slang may override (ADR-15762 slice 3).
// Cost: O(1).
pub(crate) fn slang_action_rule(name: &str) -> bool {
    matches!(
        name,
        "INFIX-EXPR" | "PREFIX-EXPR" | "POSTFIX-EXPR" | "numish" | "statement"
    ) || statement_action_keyword(name).is_some()
}

/// The keyword of a core `statement-control` production a slang's actions role
/// may override (`method statement-control:sym<given>(Mu $/)`, which `callsame`s
/// into the core action): the statement the Rust parser built for that keyword is
/// handed to the override as a RakuAST node, and the node it attaches replaces
/// the statement. Only the block forms; a statement modifier is not the
/// production.
// Cost: O(1).
pub(crate) fn statement_action_keyword(name: &str) -> Option<&'static str> {
    let rest = name
        .strip_prefix("statement-control:sym<")
        .or_else(|| name.strip_prefix("statement_control:sym<"))?
        .strip_suffix('>')?;
    ["given", "for", "if", "while"]
        .into_iter()
        .find(|keyword| *keyword == rest)
}

/// Register the override of the core action `name`.
// Cost: O(k), k = registered overrides.
pub(in crate::parser) fn register_action(name: &str) {
    HOOKS.with(|h| {
        let mut hooks = h.borrow_mut();
        if !hooks.actions.iter().any(|a| a == name) {
            hooks.actions.push(name.to_string());
        }
    });
}

/// Note the module whose `use` activated the slang.
pub(in crate::parser) fn set_activator(module: &str) {
    HOOKS.with(|h| h.borrow_mut().activator = Some(module.to_string()));
}

/// The module after whose `use` the registered action overrides apply, and
/// whether any is registered with a host to run it.
// Cost: O(1).
pub(crate) fn slang_action_activator() -> Option<String> {
    HOOKS.with(|h| {
        let hooks = h.borrow();
        (hooks.host.is_some() && !hooks.actions.is_empty())
            .then(|| hooks.activator.clone())
            .flatten()
    })
}

/// Whether the slang overrides the core action `rule`.
// Cost: O(k), k = registered overrides.
pub(crate) fn slang_overrides_action(rule: &str) -> bool {
    HOOKS.with(|h| h.borrow().actions.iter().any(|a| a == rule))
}

/// Run the slang's override of the core action `rule` over `node`.
// Cost: the slang's own action.
pub(crate) fn run_slang_action(rule: &str, node: Value, source: &str) -> Result<Value, String> {
    let host = HOOKS
        .with(|h| h.borrow().host.clone())
        .ok_or_else(|| "no slang host is running".to_string())?;
    host.run_action(rule, node, source)
}

/// [`run_slang_action`] for a production at character offsets `start..` of its
/// unit's text `source`, as `span` places it (a `statement` override).
// Cost: the slang's own action, plus O(n) to send `source`.
pub(crate) fn run_slang_action_at(
    rule: &str,
    node: Value,
    source: &str,
    start: usize,
    span: crate::slang_link::ActionSpan,
) -> Result<Value, String> {
    let host = HOOKS
        .with(|h| h.borrow().host.clone())
        .ok_or_else(|| "no slang host is running".to_string())?;
    host.run_action_at(rule, node, source, start, Some(span))
}

/// The symbol of a `category:sym<name>` rule name: `name`.
// Cost: O(n), n = name length.
fn hook_symbol(rule: &str) -> Option<&str> {
    let (_, rest) = rule.split_once(":sym<")?;
    rest.strip_suffix('>').filter(|sym| !sym.is_empty())
}

/// The literal a token body starts with: `'twice' ...` or `"twice" ...`, or
/// the candidate's own symbol `sym` for a leading `<sym>` / `<.sym>`.
// Cost: O(n), n = body length.
fn leading_literal(body: &str, sym: Option<&str>) -> Option<String> {
    let mut body = body.trim_start();
    // Regex adverbs the token carries (`:ratchet 'twice'`, `:!s`) stand before the
    // first atom and match nothing themselves.
    while let Some(rest) = body.strip_prefix(':') {
        let word = rest.trim_start_matches('!');
        let end = word
            .find(|c: char| !(c.is_alphanumeric() || c == '_' || c == '-'))
            .unwrap_or(word.len());
        if end == 0 {
            break;
        }
        // A case- or mark-insensitive literal is not matched by `starts_with`.
        if matches!(
            &word[..end],
            "i" | "ignorecase" | "ii" | "m" | "ignoremark" | "mm"
        ) {
            return None;
        }
        body = word[end..].trim_start();
    }
    if body.starts_with("<sym>") || body.starts_with("<.sym>") {
        return sym.map(str::to_string);
    }
    // A leading group without alternatives (`[ <sym> {} <.check> ] ...`, OO::Plugin's
    // `trait_mod:sym<for>`) starts where its own first atom does.
    if let Some(group) = body.strip_prefix('[') {
        let mut depth = 0usize;
        for (at, c) in group.char_indices() {
            match c {
                '[' | '(' | '<' | '{' => depth += 1,
                '>' | '}' | ')' => depth = depth.saturating_sub(1),
                ']' if depth == 0 => return leading_literal(&group[..at], sym),
                ']' => depth -= 1,
                '|' | '\'' | '"' if depth == 0 => return None,
                _ => {}
            }
        }
        return None;
    }
    let quote = body.chars().next().filter(|c| matches!(c, '\'' | '"'))?;
    let inner = &body[1..];
    let end = inner.find(quote)?;
    let literal = &inner[..end];
    (!literal.is_empty() && !literal.contains('\\')).then(|| literal.to_string())
}

/// Register the hook for the override `name` with token source `body`.
// Cost: O(n), n = body length.
pub(in crate::parser) fn register_hook(name: &str, body: Option<&str>) {
    clear_hook_memo();
    // A statement parsed ahead of the `use` that activates the slang, under the grammar
    // without this production, must not be replayed.
    crate::parser::invalidate_all_memos();
    HOOKS.with(|h| {
        let mut hooks = h.borrow_mut();
        hooks.rules.retain(|r| r.rule != name);
        hooks.rules.push(HookRule {
            rule: name.to_string(),
            prefix: body.and_then(|body| leading_literal(body, hook_symbol(name))),
            first_chars: body.and_then(alternation_first_chars),
        });
    });
}

/// The host that serves the registered hooks of this unit.
pub(in crate::parser) fn set_host(host: SlangHost) {
    clear_hook_memo();
    HOOKS.with(|h| h.borrow_mut().host = Some(Rc::new(host)));
}

/// Record that `module`'s slang is active from here on.
// Cost: O(1) amortized.
pub(in crate::parser) fn note_slang_activation(
    module: &str,
    args: Option<Vec<super::slang_use::SlangUseArg>>,
) {
    HOOKS.with(|h| h.borrow_mut().activations.push((module.to_string(), args)));
}

/// The slang activations in force where the parser is.
// Cost: O(a), a = activations (cloned).
pub(in crate::parser) fn slang_activations() -> Vec<super::slang_lang::SlangUseSpec> {
    HOOKS.with(|h| h.borrow().activations.clone())
}

pub(in crate::parser) fn reset_hooks() {
    clear_hook_memo();
    HOOKS.with(|h| *h.borrow_mut() = SlangHooks::default());
}

pub(in crate::parser) fn hooks_snapshot() -> SlangHooks {
    HOOKS.with(|h| h.borrow().clone())
}

pub(in crate::parser) fn restore_hooks(saved: SlangHooks) {
    clear_hook_memo();
    HOOKS.with(|h| *h.borrow_mut() = saved);
}

// Cost: O(1) when the table is empty, O(n) otherwise, n = remembered answers.
fn clear_hook_memo() {
    HOOK_MEMO.with(|m| {
        let mut memo = m.borrow_mut();
        if !memo.is_empty() {
            memo.clear();
        }
    });
}

/// The byte offset of character offset `chars` in `text`.
// Cost: O(n), n = the offset.
fn byte_offset(text: &str, chars: usize) -> usize {
    text.char_indices()
        .nth(chars)
        .map_or(text.len(), |(at, _)| at)
}

/// Parse the core production `rule` at character offset `pos` of `input` for
/// the slang host: the character offset it ends at and its node.
// Cost: the parse of the production.
fn serve_back_call(
    input: &str,
    rule: &str,
    pos: usize,
    dynamics: crate::slang_link::BackCallDynamics,
) -> crate::slang_link::HostAnswer {
    let start = byte_offset(input, pos);
    let text = &input[start..];
    // A statement list (or statement) the host asks for stands inside a block,
    // whose override resets `$*IN_REGEX_ASSERTION` (see `infix_stopper`).
    let stopper = dynamics.in_regex_assertion && !matches!(rule, "statementlist" | "statement");
    let _stopper = crate::parser::infix_stopper::enter(text, stopper);
    crate::rakuast::slang_bridge::parse_production(rule, text)
        .map(|found| found.map(|(len, node)| (input[..start + len].chars().count(), node)))
}

/// The statement list at `input` as the slang's `statementlist` wrapper parses it
/// (ADR-16888 §2.2): the text after it and its statements. `None` when no
/// wrapper applies here (none registered, this list is the wrapper's own
/// delegation, or the wrapper declined).
// Cost: O(1) with no wrapper; otherwise the slang's own method plus the parse
// of the list.
pub(in crate::parser) fn statementlist_wrapper(
    input: &str,
    suppressed: bool,
) -> Option<PResult<'_, Vec<Stmt>>> {
    if suppressed {
        return None;
    }
    let host = HOOKS.with(|h| {
        let hooks = h.borrow();
        hooks
            .wrappers
            .iter()
            .any(|w| w == "statementlist")
            .then(|| hooks.host.clone())
            .flatten()
    })?;
    let fail = |message: String| {
        Some(Err(PError::fatal_at(
            format!("slang method 'statementlist': {message}"),
            input,
        )))
    };
    let block = super::slang_wrapper_block::take_routine_body();
    let unit = crate::parser::primary::unit_text_at(input);
    let unit = unit.as_ref().map(|(text, start)| (&**text, *start));
    let answer = host.run_hook(
        "statementlist",
        input,
        unit,
        block,
        &mut |rule, pos, dynamics| serve_back_call(input, rule, pos, dynamics),
    );
    match answer {
        Ok(None) => None,
        Ok(Some((end, node))) => match crate::rakuast::slang_bridge::lower_statements(&node) {
            Ok(stmts) => Some(Ok((&input[byte_offset(input, end)..], stmts))),
            Err(e) => fail(e.message.to_string()),
        },
        Err(message) => fail(message),
    }
}

/// Whether a slang wraps the core `statementlist` (ADR-16888).
// Cost: O(k), k = registered wrappers.
pub(in crate::parser) fn statementlist_wrapped() -> bool {
    HOOKS.with(|h| h.borrow().wrappers.iter().any(|w| w == "statementlist"))
}

/// Whether the list parse being entered is a wrapper's own delegation; clears
/// the mark.
// Cost: O(1).
pub(in crate::parser) fn take_wrapper_back_call() -> bool {
    WRAPPER_BACK_CALL.with(|f| f.replace(false))
}

/// Run the slang's productions of `category` at the start of `input`: the text
/// after the first one that matches and the node its action attached. `None`: no
/// hook applies here (no slang, or no candidate matched).
// Cost: O(1) with no hook registered; otherwise the slang's own run.
fn run_category<'a>(category: &[&str], input: &'a str) -> Option<Result<(&'a str, Value), PError>> {
    // With no hook registered (no slang in force) there is no candidate to
    // run: answer before hashing the position for the memo, which every
    // statement and term position of an ordinary unit would otherwise pay.
    if HOOKS.with(|h| h.borrow().rules.is_empty()) {
        return None;
    }
    // The category list is one of a few constant slices: its address names it.
    // The head of the text joins the key, so a freed temporary text another one
    // reuses the address of cannot answer for it.
    let head = input
        .as_bytes()
        .iter()
        .take(64)
        .fold(0xcbf29ce484222325u64, |h, b| {
            (h ^ u64::from(*b)).wrapping_mul(0x100000001b3)
        })
        ^ super::slang_multiness::slang_multiness_key();
    let key = (
        input.as_ptr() as usize,
        input.len(),
        category.as_ptr() as usize,
        head,
    );
    if let Some(known) = HOOK_MEMO.with(|m| m.borrow().get(&key).cloned()) {
        return known.map(|(left, node)| Ok((&input[input.len() - left..], node)));
    }
    let found = run_category_uncached(category, input);
    match &found {
        Some(Ok((rest, node))) => {
            HOOK_MEMO.with(|m| m.borrow_mut().insert(key, Some((rest.len(), node.clone()))));
        }
        None => {
            HOOK_MEMO.with(|m| m.borrow_mut().insert(key, None));
        }
        // An error stands for a fatal parse failure; it is not remembered.
        Some(Err(_)) => {}
    }
    found
}

// Cost: O(1) with no hook registered; otherwise the slang's own run.
fn run_category_uncached<'a>(
    category: &[&str],
    input: &'a str,
) -> Option<Result<(&'a str, Value), PError>> {
    let (rules, host) = HOOKS.with(|h| {
        let hooks = h.borrow();
        if hooks.rules.is_empty() {
            return (Vec::new(), None);
        }
        let rules: Vec<HookRule> = hooks
            .rules
            .iter()
            .filter(|r| {
                slang_hook_rule(&r.rule).is_some_and(|c| category.contains(&c))
                    && r.prefix.as_deref().is_none_or(|p| input.starts_with(p))
                    && r.first_chars.as_deref().is_none_or(|first| {
                        input.chars().next().is_some_and(|c| first.contains(&c))
                    })
            })
            .cloned()
            .collect();
        (rules, hooks.host.clone())
    });
    let host = host?;
    let unit = crate::parser::primary::unit_text_at(input);
    let unit = unit.as_ref().map(|(text, start)| (&**text, *start));
    for candidate in rules {
        let answer = host.run_hook(
            &candidate.rule,
            input,
            unit,
            None,
            &mut |rule, pos, dynamics| serve_back_call(input, rule, pos, dynamics),
        );
        match answer {
            Ok(None) => continue,
            Ok(Some((end, node))) => return Some(Ok((&input[byte_offset(input, end)..], node))),
            Err(message) => {
                return Some(Err(PError::fatal_at(
                    format!("slang production '{}': {message}", candidate.rule),
                    input,
                )));
            }
        }
    }
    None
}

/// Try the slang's `statement-control`, `routine-declarator` and
/// `scope-declarator` productions at `input`, the start of a statement, ahead of
/// the built-in ones.
// Cost: as [`run_category`].
pub(in crate::parser) fn statement_control_hook(input: &str) -> Option<PResult<'_, Stmt>> {
    let found = run_category(
        &[
            "statement-control",
            "routine-declarator",
            "scope-declarator",
            "statement-prefix",
            "package-declarator",
        ],
        input,
    )?;
    Some(found.and_then(|(rest, node)| {
        crate::rakuast::slang_bridge::lower_statement(&node)
            .map(|stmt| (rest, stmt))
            .map_err(|e| PError::fatal_at(e.message.to_string(), input))
    }))
}

/// Try the slang's `trait_mod` productions at `input`, a position where a
/// declaration's traits are parsed, ahead of the built-in traits. `None`: no
/// production matched here, the built-in traits go on. A production that raised
/// (OO::Plugin's `<.in-plug-class>` panics outside a `plug-class`, as it does on
/// rakudo) is that error.
// Cost: O(r), r = registered hook rules (none without a slang); plus
// [`run_category`] when a trait hook is registered.
pub(in crate::parser) fn trait_mod_hook(input: &str) -> Option<PError> {
    // Every declaration's trait loop asks: with no trait added, answer at once,
    // ahead of the memo table.
    let any = HOOKS.with(|h| {
        h.borrow()
            .rules
            .iter()
            .any(|r| slang_hook_rule(&r.rule) == Some("trait-mod"))
    });
    if !any {
        return None;
    }
    let found = run_category(&["trait-mod"], input)?;
    Some(match found {
        Err(e) => e,
        // TODO: apply the trait node a slang's action attached to the declaration
        // (lower a `RakuAST::Trait::*` into the declaration's traits); no slang a
        // ledger distribution uses has one that matches and attaches a node.
        Ok(_) => PError::fatal_at(
            "a slang trait_mod production matched, but applying the trait it built is not \
             supported yet"
                .to_string(),
            input,
        ),
    })
}

/// The byte length of the variable name a slang's `sigilless-variable` token
/// matches at the start of `input`, where a declaration's name stands
/// (`my NAME`, `my Int NAME`). `Ok(None)`: no slang overrides the token, or it
/// does not match here. The token runs on the slang host with rakudo's
/// `$*IN-DECL` (`variable`), so a slang that refuses its keywords there
/// (Slang::Nogil's `check-keywords`) does so itself.
// Cost: O(r), r = registered hook rules (none without a slang); plus
// [`run_category`] when the token is overridden.
pub(crate) fn sigilless_variable_len(input: &str) -> Result<Option<usize>, PError> {
    let any = HOOKS.with(|h| h.borrow().rules.iter().any(|r| slang_lexeme_rule(&r.rule)));
    if !any {
        return Ok(None);
    }
    match run_category(&["sigilless-variable"], input) {
        None => Ok(None),
        Some(Ok((rest, _))) => Ok((rest.len() < input.len()).then(|| input.len() - rest.len())),
        Some(Err(e)) => Err(e),
    }
}

/// Whether a slang added any `routine-declarator` production.
// Cost: O(r), r = registered hook rules.
pub(super) fn has_routine_declarator_hooks() -> bool {
    HOOKS.with(|h| {
        h.borrow()
            .rules
            .iter()
            .any(|r| slang_hook_rule(&r.rule) == Some("routine-declarator"))
    })
}

/// Try the slang's `routine-declarator` productions alone at `input` (after a
/// `multi`/`proto`/`only` keyword, [`super::slang_multiness`]).
// Cost: as [`run_category`].
pub(super) fn routine_declarator_hook(input: &str) -> Option<PResult<'_, Stmt>> {
    let found = run_category(&["routine-declarator"], input)?;
    Some(found.and_then(|(rest, node)| {
        crate::rakuast::slang_bridge::lower_statement(&node)
            .map(|stmt| (rest, stmt))
            .map_err(|e| PError::fatal_at(e.message.to_string(), input))
    }))
}

/// Try the slang's `term`, `value`, `number`, `routine-declarator` and
/// `scope-declarator` productions at `input`, the start of a term, ahead of the
/// built-in ones.
// Cost: as [`run_category`].
pub(in crate::parser) fn term_hook(input: &str) -> Option<PResult<'_, Expr>> {
    let found = run_category(
        &[
            "term",
            "value",
            "number",
            "routine-declarator",
            "scope-declarator",
            "statement-prefix",
        ],
        input,
    )?;
    Some(found.and_then(|(rest, node)| {
        crate::rakuast::slang_bridge::lower_expression(&node)
            .map(|expr| (rest, expr))
            .map_err(|e| PError::fatal_at(e.message.to_string(), input))
    }))
}

/// The slang's `numish` override over the numeric literal `expr` the parser just
/// read from `source` (ADR-15762 slice 3): the lowered node its action attached,
/// or `expr` itself when no slang overrides `numish` here.
// Cost: O(1) with no override; otherwise the slang's own action.
pub(in crate::parser) fn numish_hook(expr: Expr, source: &str) -> Result<Expr, PError> {
    if !slang_overrides_action("numish") || slang_action_activator().is_none() {
        return Ok(expr);
    }
    crate::rakuast::slang_bridge::lower_numish(&expr, source)
        .map_err(|e| PError::fatal_at(e.message.to_string(), source))
}

/// Parse the core production `rule` at the start of `text` for a slang token
/// that calls it (`<block>`, ADR-15762 §2.3): the text after it and the
/// statement it stands for. `None` for a production with no shim yet.
// Cost: the parse of the production.
pub(crate) fn parse_slang_shim_production<'a>(
    rule: &str,
    text: &'a str,
) -> Option<Result<(&'a str, Stmt), PError>> {
    match rule {
        // rakudo's `block` is always a block: `{}` and `{ a => 1 }` are not
        // hash composers here, and what follows the `}` belongs to the
        // slang's own token (`[ {} ]*` in EEL's patterns, #20026), not to an
        // expression the statement-level `block_stmt` would continue.
        "block" => Some(
            crate::parser::stmt::control::parsed_block(
                text,
                text,
                crate::ast::parsed::BlockParams::None,
            )
            .and_then(|(rest, block)| {
                crate::parser::stmt::control::finish(crate::ast::parsed::ParsedStmt::BareBlock(
                    block,
                ))
                .map(|stmt| (rest, stmt))
                .map_err(PError::from_typed)
            }),
        ),
        // `<routine-def=.key-origin('routine-def', 'sub')>`: the rest of a `sub`
        // declaration after its keyword, which a slang spells as it likes
        // (`lambda`, `λ`).
        "routine-def" => Some(ws(text).and_then(|(text, _)| {
            // After a `multi`/`proto`/`only` keyword (#16888).
            let multiness = super::take_slang_multiness();
            if multiness == Some(super::Multiness::Proto) {
                return crate::parser::stmt::class::proto_sub_after_keyword(text);
            }
            let multi = multiness == Some(super::Multiness::Multi);
            crate::parser::stmt::sub::sub_decl_body(text, multi, false, false).or_else(|named| {
                // No name: the anonymous forms `λ ($n) { ... }`.
                match crate::parser::primary::ident::sub_after_keyword(text) {
                    Ok(Some((rest, expr))) => Ok((rest, Stmt::Expr(expr))),
                    _ => Err(named),
                }
            })
        })),
        // The same for the rest of a `method` declaration (`def`, `method`).
        "method-def" => Some(
            ws(text).and_then(|(text, _)| match super::take_slang_multiness() {
                Some(super::Multiness::Proto) => {
                    crate::parser::stmt::class::proto_method_after_keyword(text)
                }
                multiness => crate::parser::stmt::sub_param::method_decl_body(
                    text,
                    multiness == Some(super::Multiness::Multi),
                    false,
                ),
            }),
        ),
        // `<statement>`: one statement, without its terminating `;`.
        "statement" => Some(crate::parser::stmt::statement_pub(text)),
        _ => None,
    }
}

/// Parse the variable (`$x`, `@a`, `%h`, `&f`, with its twigil) at the start of
/// `text` for a slang token that calls the core `<variable>`: the text after it
/// and its expression.
// Cost: the parse of the variable.
pub(crate) fn parse_slang_variable(text: &str) -> Option<(&str, Expr)> {
    use crate::parser::primary::var::{array_var, code_var, hash_var, scalar_var};
    let parser = match text.chars().next()? {
        '$' => scalar_var,
        '@' => array_var,
        '%' => hash_var,
        '&' => code_var,
        _ => return None,
    };
    parser(text).ok()
}

/// Parse the argument list at the start of `text` for a slang token that calls
/// the core `<arglist>`: the text after it and its arguments.
// Cost: the parse of the list.
pub(crate) fn parse_slang_arglist(text: &str) -> Option<(&str, Vec<crate::ast::CallArg>)> {
    crate::parser::stmt::parse_arglist_pub(text).ok()
}

/// Parse the statement list at the start of `text` for a slang token that calls
/// the core `<statementlist>` (ADR-16888): the text after it and its statements.
// Cost: the parse of the list.
pub(crate) fn parse_slang_statementlist(text: &str) -> Option<(&str, Vec<Stmt>)> {
    WRAPPER_BACK_CALL.with(|f| f.set(true));
    let parsed = crate::parser::stmt::stmtlist::stmt_list_with_mode(text, false, false);
    WRAPPER_BACK_CALL.with(|f| f.set(false));
    parsed.ok()
}

/// Parse the parameters of a slang token's `<signature>` at the start of `text`
/// (what stands between the parentheses of `sub f(...)`): the text after them,
/// the parameters and the return type.
// Cost: the parse of the parameter list.
pub(crate) fn parse_slang_signature(
    text: &str,
) -> Option<(&str, Vec<crate::ast::ParamDef>, Option<String>)> {
    let (rest, (params, returns)) =
        crate::parser::stmt::parse_param_list_with_return_pub(text).ok()?;
    Some((rest, params, returns))
}

/// Parse the one trait at the start of `text` for a slang token that calls the
/// core `<trait>`: the text after it and the trait as the source wrote it.
// Cost: the parse of the trait.
pub(crate) fn parse_slang_trait(
    text: &str,
) -> Option<(&str, crate::ast::routine_trait::RoutineTrait)> {
    let (rest, mut traits) = crate::parser::stmt::parse_one_trait_pub(text).ok()?;
    if traits.source_traits.len() != 1 {
        return None;
    }
    Some((rest, traits.source_traits.remove(0)))
}

/// Parse the expression a `for` iterates (`for EXPR {`) at the start of `text`
/// for a slang token that calls the core `<EXPR>` as `for` does: the text after
/// it and the expression. The block that follows is not part of it.
// Cost: the parse of the expression.
pub(crate) fn parse_slang_for_expr(text: &str) -> Option<(&str, Expr)> {
    super::super::assign::parse_comma_or_expr(text).ok()
}

/// Parse a pointy block (`-> $x { ... }`) at the start of `text` for a slang
/// token that calls the core `<pointy-block>`: the text after it and the block
/// as the lambda expression it is. `None` for a bare block, which the caller
/// parses with the `<block>` shim.
// Cost: the parse of the block.
pub(crate) fn parse_slang_pointy_block(text: &str) -> Option<(&str, Expr)> {
    if !(text.starts_with("->") || text.starts_with("<->")) {
        return None;
    }
    crate::parser::primary::misc::arrow_lambda(text).ok()
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&HOOKS, SlangHooks::default());
    unit.take(&HOOK_MEMO, std::collections::HashMap::new());
    unit.take_cell(&WRAPPER_BACK_CALL, false);
}

#[cfg(test)]
mod prefix_tests {
    use super::leading_literal;

    #[test]
    fn the_literal_after_regex_adverbs_is_the_prefix() {
        assert_eq!(
            leading_literal("'mold' <.end-keyword>", None),
            Some("mold".into())
        );
        assert_eq!(
            leading_literal(":ratchet 'aggsub'\n\t\t<.end-keyword>", None),
            Some("aggsub".into())
        );
        assert_eq!(
            leading_literal(":!s :ratchet \"x\"", None),
            Some("x".into())
        );
    }

    #[test]
    fn a_leading_sym_is_the_candidates_own_symbol() {
        assert_eq!(
            leading_literal("<.sym><.kok> <longname>", Some("bnf-grammar")),
            Some("bnf-grammar".into())
        );
        assert_eq!(
            leading_literal(":ratchet <sym> <.ws>", Some("twice")),
            Some("twice".into())
        );
    }

    #[test]
    fn a_leading_plain_group_starts_with_its_first_atom() {
        assert_eq!(
            leading_literal(
                "[ <sym> {} <.in-plug-class( 'for' )> ] <ptype-name-list>",
                Some("for")
            ),
            Some("for".into())
        );
        assert_eq!(leading_literal("[ 'a' | 'b' ] <x>", None), None);
    }

    #[test]
    fn no_prefix_when_the_first_atom_is_not_a_plain_literal() {
        assert_eq!(leading_literal(":ratchet <.ws> 'a'", None), None);
        assert_eq!(leading_literal(":my $x = 1; 'a'", None), None);
        // A case-insensitive literal is not matched by `starts_with`.
        assert_eq!(leading_literal(":i 'abc'", None), None);
        assert_eq!(leading_literal("<sym> 'a'", None), None);
    }
}
