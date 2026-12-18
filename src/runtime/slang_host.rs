//! The slang host (ADR-15762 §2.2): runs a slang's tokens and actions when the
//! parser reaches a hookable production. The host is the program interpreter,
//! which loaded the slang module at parse time; the parser reaches it through
//! nested calls on the parse's own thread (`slang_host_inline.rs`, ADR-17558
//! §2.8). The separate host thread and its channels are retired (§7.20).
//!
//! Positions are character offsets into `source`, the unit's text when the
//! parser has it (the production then starts at the hook's `start`, and the
//! cursor's `.orig` and `.from` are the unit's, as rakudo's are), else the text
//! from the start of the production to the end of the unit. The host owns the
//! composed grammar and actions objects.
//!
//! The request types are in [`crate::slang_link`], a leaf the parser may name.

use crate::value::ItemValueExt;
use super::*;
use std::cell::RefCell;
use crate::slang_link::HostAnswer;

thread_local! {
    /// The entry of the Raku side of the host, evaluated on the first hook.
    static HOST_ENTRY: RefCell<Option<Value>> = const { RefCell::new(None) };
    /// The roles the host's grammar and actions were last composed from: a
    /// hook with the same roles reuses them without asking the Raku side.
    static COMPOSED_ROLES: RefCell<Option<(Vec<Value>, Vec<Value>)>> = const { RefCell::new(None) };
    /// The last source text handed to the Raku side, and the `Str` made of it.
    static SOURCE_VALUE: RefCell<Option<(String, Value)>> = const { RefCell::new(None) };
    /// How many hooks are running inside one another (a slang production in a
    /// block another one's shim parsed).
    static HOOK_DEPTH: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
}

/// Whether a slang hook is running on this thread: the host sees none of the
/// importing unit's lexicals, so it must not judge a variable undeclared.
// Cost: O(1).
pub(super) fn in_hook() -> bool {
    HOOK_DEPTH.with(std::cell::Cell::get) > 0
}

/// The `Str` of `source` for the Raku side: the same value as the previous
/// hook's when the text is the same (the unit's, for every hook in it), so the
/// regex engine's subject cache, keyed on the payload, reuses the chars it
/// collected instead of rebuilding them from the whole unit on every hook.
// Cost: O(n), n = source length, for the content compare (a memcmp); a copy
// of the text when it changed.
fn source_value(source: &str) -> Value {
    SOURCE_VALUE.with(|cache| {
        let mut cache = cache.borrow_mut();
        if let Some((text, value)) = cache.as_ref()
            && text == source
        {
            return value.clone();
        }
        let value = Value::str(source.to_string());
        *cache = Some((source.to_string(), value.clone()));
        value
    })
}

/// The bound on nested hooks: the source's nesting is untrusted input
/// (docs/security.md, resource bounds), so a deeper one is a catchable error.
const MAX_HOOK_DEPTH: u32 = 64;

/// The Raku side of the host: the base grammar and actions the slang's roles
/// are composed onto, and the entry the loop calls (ADR-15762 §2.3, §2.4).
/// `block`, `signature` and `trait` are shims: the core production is the Rust parser's, reached by a
/// back-call. `end-keyword` is rakudo's own token.
const HOST_PRELUDE: &str = include_str!("slang_host_raku/prelude.raku");

/// The stubs of the resolver, compilation unit and base actions a production reads
/// (`$*R`, `$*CU`, `attach`).
pub(super) const HOST_STUBS: &str = include_str!("slang_host_raku/stubs.raku");

/// The entry of the host: runs one production and answers its node.
const HOST_ENTRY_SOURCE: &str = include_str!("slang_host_raku/entry.raku");

impl Interpreter {
    /// Run one hook: compose the slang's grammar and actions, match the
    /// production and read its node.
    // Cost: the token and the action.
    pub(super) fn hook_answer(&mut self, request: crate::slang_link::HookRequest) -> HostAnswer {
        let depth = HOOK_DEPTH.with(std::cell::Cell::get);
        if depth >= MAX_HOOK_DEPTH {
            return Err(format!(
                "slang productions nest deeper than {MAX_HOOK_DEPTH} levels"
            ));
        }
        HOOK_DEPTH.with(|d| d.set(depth + 1));
        let roles = (host_values(&request.roles.0), host_values(&request.roles.1));
        let answer = self
            .compose_slang_host(&roles)
            .and_then(|()| self.run_slang_hook(request));
        HOOK_DEPTH.with(|d| d.set(depth));
        answer
    }

    /// The host's entry sub, compiled on first use.
    // Cost: O(1) after the first call, which compiles the host program.
    fn slang_host_entry(&mut self) -> Result<Value, String> {
        if let Some(run) = HOST_ENTRY.with(|e| e.borrow().clone()) {
            return Ok(run);
        }
        let entry = self
            .eval_code_string(&format!("{HOST_PRELUDE}{HOST_STUBS}{HOST_ENTRY_SOURCE}"))
            .map_err(|e| e.message.to_string())?;
        HOST_ENTRY.with(|e| *e.borrow_mut() = Some(entry.clone()));
        Ok(entry)
    }

    /// Compose (or reuse) the grammar and actions classes for the slang's
    /// current roles.
    // Cost: O(r) when the roles are unchanged, r = roles; the composition
    // otherwise.
    fn compose_slang_host(&mut self, roles: &(Vec<Value>, Vec<Value>)) -> Result<(), String> {
        if COMPOSED_ROLES.with(|c| c.borrow().as_ref() == Some(roles)) {
            return Ok(());
        }
        let run = self.slang_host_entry()?;
        let args = vec![
            Value::str(String::new()),
            Value::str(String::new()),
            Value::array(roles.0.clone()),
            Value::array(roles.1.clone()),
            Value::pair("compose-only".to_string(), Value::TRUE),
        ];
        self.call_sub_value(run, args)
            .map_err(|e| e.message.to_string())?;
        COMPOSED_ROLES.with(|c| *c.borrow_mut() = Some(roles.clone()));
        Ok(())
    }

    /// Match `rule` at character offset `start` of `source` with the composed
    /// grammar and read the node its action attached.
    // Cost: the token and the action.
    fn run_slang_hook(&mut self, request: crate::slang_link::HookRequest) -> HostAnswer {
        let crate::slang_link::HookRequest {
            rule,
            source,
            start,
            node,
            block,
            span,
            roles,
            package,
        } = request;
        let (rule, source) = (rule.as_str(), source.as_str());
        let run = self.slang_host_entry()?;
        let grammar_roles = Value::array(host_values(&roles.0));
        let action_roles = Value::array(host_values(&roles.1));
        let answer = self
            .call_sub_value(
                run,
                {
                    let mut args = vec![
                        Value::str(rule.to_string()),
                        source_value(source),
                        grammar_roles,
                        action_roles,
                        Value::pair(
                            "pos".to_string(),
                            Value::int(
                                crate::value::match_helpers::cp_to_grapheme_index(source, start)
                                    as i64,
                            ),
                        ),
                    ];
                    if let Some(node) = node {
                        args.push(Value::pair("node".to_string(), node.to_value()));
                    }
                    if let Some(block) = block {
                        args.push(Value::pair("block".to_string(), block.to_value()));
                    }
                    // The host's resolver binds into the unit's own packages
                    // (ADR-19903).
                    if let Some(package) = package {
                        args.push(Value::pair(
                            "package".to_string(),
                            Value::package(Symbol::intern(&package)),
                        ));
                    }
                    if let Some(span) = span {
                        args.push(Value::pair(
                            "to".to_string(),
                            Value::int(
                                crate::value::match_helpers::cp_to_grapheme_index(source, span.end)
                                    as i64,
                            ),
                        ));
                        if let Some(file) = span.file {
                            args.push(Value::pair("file".to_string(), Value::str(file)));
                        }
                        if span.parse_scope {
                            args.push(Value::pair("parse-scope".to_string(), Value::TRUE));
                        }
                    }
                    args
                },
            )
            .map_err(|e| e.message.to_string())?;
        let Some(items) = answer.as_list_items() else {
            return Ok(None);
        };
        let end = items
            .first()
            .and_then(Value::as_int)
            .filter(|n| *n >= 0)
            .ok_or_else(|| "slang token answered no end position".to_string())?;
        let node = items.get(1).cloned().unwrap_or(Value::NIL);
        // A node a class wrapped (an instance over a `RakuAst` base) stands for
        // that base.
        let node = match node.view() {
            ValueView::Instance { attributes, .. } => attributes.rakuast_base().unwrap_or(node),
            _ => node,
        };
        // A lexeme token answers where it ends, not a node.
        if crate::parser::slang_lexeme_rule(rule) {
            return Ok(Some((end as usize, crate::rakuast::Item::Lit(crate::ast::Literal::NIL))));
        }
        if !matches!(node.view(), ValueView::RakuAst(_)) {
            return Err(format!(
                "slang production '{rule}' produced no RakuAST node (its action must attach one)"
            ));
        }
        Ok(Some((end as usize, crate::rakuast::Item::from_value(&node))))
    }

    /// `$grammar.HOW.find_method($grammar, 'statementlist')` on a slang grammar
    /// handle: the core production's method, which a slang's override captures
    /// and delegates to (ADR-16888 §2.3). A `Method` (EEL tests `~~ Method`)
    /// invoked with the cursor as its invocant, which asks the parser to parse
    /// the core rule at it; extra arguments (`arglist(|args)`) are ignored.
    // Cost: O(1) (compiles a one-line method).
    pub(super) fn slang_core_method(&mut self, invocant: &Value, name: &str) -> Option<Value> {
        let ValueView::Instance { class_name, .. } = invocant.view() else {
            return None;
        };
        // `nqp::findmethod($*LANG.slang_actions('MAIN'), 'statement')` on the
        // actions handle: the core action a slang's override delegates to
        // (BDD::Behave calls it as `(self, $match)`). The core node is the
        // `Match`'s `.ast` already, so the core action answers it, as the
        // host's own base actions do.
        if class_name.as_str() == super::slang_activation::ACTIONS_HANDLE_CLASS
            && crate::parser::slang_action_rule(name)
        {
            return self.eval_code_string("method (Mu $/) { $/.ast }").ok();
        }
        if !crate::parser::slang_host_wrapped_rule(name) {
            return None;
        }
        if class_name.as_str() != super::slang_activation::GRAMMAR_HANDLE_CLASS {
            return None;
        }
        self.eval_code_string(&format!(
            "method (*@) {{ __mutsu_slang_shim('{name}', self) }}"
        ))
        .ok()
    }

    /// `__mutsu_slang_shim($rule, $cursor)`: the grammar's shim for a core
    /// production. Asks the parser (a back-call) to parse `$rule` at the
    /// cursor's position and answers a cursor spanning it whose `.ast` is the
    /// node the parser built.
    // Cost: the parser's own parse of the production plus O(n), n = subject length.
    pub(super) fn builtin_slang_shim(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let rule = args.first().map(Value::to_string_value).unwrap_or_default();
        let cursor = args.get(1).cloned().unwrap_or(Value::NIL);
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = cursor.view()
        else {
            return Err(RuntimeError::new("slang shim called without a cursor"));
        };
        let pos = attributes
            .as_map()
            .get("pos")
            .and_then(Value::as_int)
            .unwrap_or(0)
            .max(0) as usize;
        // The subject is shared, not copied: it is the unit's whole text.
        let orig = attributes
            .as_map()
            .get("orig")
            .cloned()
            .unwrap_or_else(|| Value::str(String::new()));
        let dynamics = crate::slang_link::BackCallDynamics {
            in_regex_assertion: self
                .get_dynamic_var("*IN_REGEX_ASSERTION")
                .is_ok_and(|v| v.truthy()),
        };
        let answer = self.slang_back_call(&rule, pos, dynamics)?;
        let class = class_name.resolve();
        match answer.map_err(RuntimeError::new)? {
            Some((end, node)) => {
                // The matched text, sliced from the subject's chars (the regex
                // engine's cached target for this payload) rather than by
                // walking the unit from its start.
                let subject = crate::runtime::MatchTarget::primed_subject(&orig);
                let matched = crate::runtime::MatchTarget::new(subject.as_str()).span_str(pos, end);
                let cursor = crate::runtime::regex::regex_cursor::make_cursor_value_of(&class, orig, pos as i64, end as i64, false);
                if let ValueView::Instance { attributes, .. } = cursor.view() {
                    attributes.insert("str", Value::str(matched));
                    // The match's own nodes: an action may edit them in place.
                    attributes.insert("ast", (crate::rakuast_model::fresh_copy::fresh_copy(&node)).to_value());
                }
                Ok(cursor)
            }
            None => Ok(crate::runtime::regex::regex_cursor::make_cursor_value_of(
                &class, orig, pos as i64, -1, true,
            )),
        }
    }

    /// Ask the parser to parse the core production `rule` at `pos` and wait for
    /// its answer, serving a hook the parser starts meanwhile: a slang
    /// production inside the block it parses runs inside this call.
    // Cost: the parser's own parse of the production.
    fn slang_back_call(
        &mut self,
        rule: &str,
        pos: usize,
        dynamics: crate::slang_link::BackCallDynamics,
    ) -> Result<HostAnswer, RuntimeError> {
        self.in_process_back_call(rule, pos, dynamics)
            .ok_or_else(|| RuntimeError::new("a slang shim ran outside a slang production"))
    }
}

/// The runtime values of a slang's roles.
// Cost: O(r), r = roles.
fn host_values(roles: &[crate::ast::HostValue]) -> Vec<Value> {
    use crate::value::HostValueExt;
    roles.iter().map(|role| role.value().clone()).collect()
}
