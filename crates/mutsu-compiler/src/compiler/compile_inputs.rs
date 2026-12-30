//! What a compile read besides its AST (ADR-11756 §2.2).
//!
//! A cached compile result may be reused only if a fresh compile now would see
//! the same inputs. The compiler's reads of state outside the `stmts` it is
//! handed therefore go through the wrappers here. While a recording is open
//! (the compile of a cacheable module mainline), each wrapper logs its
//! question and the answer it got. A later load re-asks every logged question
//! ([`CompileInputs::first_changed`]) and uses the cached result only if every
//! answer is unchanged.
//!
//! A read that cannot be summarised as a question and an answer, such as a
//! compile-time re-parse (it consults the parser's whole scope state), marks
//! the compile uncacheable instead.
//!
//! Outside a recording, every wrapper is a plain pass-through.

use std::cell::RefCell;
use std::collections::BTreeMap;

/// One question a compile asked of state outside its AST.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, serde::Serialize, serde::Deserialize)]
pub enum InputKey {
    /// `parser::is_imported_function(name)`.
    ImportedFunction(String),
    /// `parser::is_user_declared_type(name)`.
    UserDeclaredType(String),
    /// `parser::is_user_declared_enum_value(name)`.
    UserDeclaredEnumValue(String),
    /// `parser::is_imported_value_term(name)`.
    ImportedValueTerm(String),
    /// `parser::current_language_version_starts_with(prefix)`.
    LanguageVersionStartsWith(String),
    /// `nqp_ops_sys::uname_const_value(name)`, folded into a constant.
    UnameConst(String),
    /// Whether no user infix operator is registered anywhere in the process
    /// (`vm_jit::USER_INFIX_DECLS == 0`): constant folding is off once one is
    /// (`Compiler::const_fold_enabled`), so the folded and the unfolded
    /// compile of the same module differ.
    NoUserInfixDecls,
    /// Whether the static-outer latch is set
    /// (`parser::static_outer_latch::static_outer_observed`): a sub declared
    /// below its unit's top level carries a static view only under it
    /// (`Compiler::note_static_view_plans`), and the latch is process-global,
    /// set by whichever unit a process read first (#19166).
    StaticOuterObserved,
    /// Whether a unit read so far may hold a `succeed`
    /// (`parser::succeed_latch::succeed_observed`): only then does a block with
    /// a `when` of its own take one that code it calls raises. As process-global
    /// as [`Self::StaticOuterObserved`].
    SucceedObserved,
    /// The variables, constants and types a `use` of `module` with `tags`
    /// binds in its block, by the parse-time scan of `module`
    /// (`Compiler::block_imported_vars_fingerprint`).
    BlockImportedVars { module: String, tags: Vec<String> },
}

/// The answer a question got.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum InputValue {
    Bool(bool),
    Int(Option<i64>),
    Text(String),
}

/// Everything one recorded compile asked, with the answers it got.
#[derive(Debug, Default, Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct CompileInputs {
    answers: BTreeMap<InputKey, InputValue>,
}

impl CompileInputs {
    /// Whether every recorded question still gets the recorded answer.
    // Cost: O(q), q = recorded questions (each re-asked once).
    /// The modules whose parse-time export scan the compile read
    /// ([`InputKey::BlockImportedVars`]): a validation needs their scans.
    // Cost: O(q), q = recorded questions.
    pub fn scanned_modules(&self) -> impl Iterator<Item = &str> {
        self.answers.keys().filter_map(|key| match key {
            InputKey::BlockImportedVars { module, .. } => Some(module.as_str()),
            _ => None,
        })
    }

    /// The first recorded question whose answer changed, with the recorded
    /// and the current answer, if any.
    // Cost: O(q), q = recorded questions (each re-asked once).
    pub fn first_changed(&self) -> Option<(&InputKey, &InputValue, InputValue)> {
        self.answers.iter().find_map(|(key, value)| {
            let now = ask(key);
            (now != *value).then_some((key, value, now))
        })
    }

    /// Number of recorded questions.
    #[cfg(test)]
    pub fn len(&self) -> usize {
        self.answers.len()
    }

    /// Whether nothing was recorded.
    #[cfg(test)]
    pub fn is_empty(&self) -> bool {
        self.answers.is_empty()
    }
}

/// The result of a finished recording.
pub enum Recorded {
    /// The compile may be cached under these inputs.
    Cacheable(CompileInputs),
    /// The compile read something that cannot be validated later.
    Uncacheable(&'static str),
}

#[derive(Default)]
struct Recorder {
    inputs: CompileInputs,
    uncacheable: Option<&'static str>,
}

thread_local! {
    static RECORDING: RefCell<Option<Recorder>> = const { RefCell::new(None) };
}

/// Keeps a recording open; [`RecordingGuard::finish`] closes it.
pub struct RecordingGuard {
    finished: bool,
}

impl RecordingGuard {
    /// Close the recording and return what it captured.
    // Cost: O(1).
    pub fn finish(mut self) -> Recorded {
        self.finished = true;
        let recorder = RECORDING
            .with(|r| r.borrow_mut().take())
            .unwrap_or_default();
        match recorder.uncacheable {
            Some(reason) => Recorded::Uncacheable(reason),
            None => Recorded::Cacheable(recorder.inputs),
        }
    }
}

impl Drop for RecordingGuard {
    fn drop(&mut self) {
        if !self.finished {
            RECORDING.with(|r| *r.borrow_mut() = None);
        }
    }
}

/// Open a recording for the compile about to run. `None` if one is already
/// open on this thread: a compile nested in a recorded one is part of it, and
/// its reads are logged by the outer recording.
// Cost: O(1).
pub fn start() -> Option<RecordingGuard> {
    RECORDING.with(|r| {
        let mut r = r.borrow_mut();
        if r.is_some() {
            return None;
        }
        *r = Some(Recorder::default());
        Some(RecordingGuard { finished: false })
    })
}

// Cost: O(log q), q = questions recorded so far.
fn record(key: InputKey, value: InputValue) {
    RECORDING.with(|r| {
        if let Some(recorder) = r.borrow_mut().as_mut() {
            recorder.inputs.answers.insert(key, value);
        }
    });
}

/// Mark the open recording (if any) uncacheable.
// Cost: O(1).
pub fn mark_uncacheable(reason: &'static str) {
    RECORDING.with(|r| {
        if let Some(recorder) = r.borrow_mut().as_mut() {
            recorder.uncacheable.get_or_insert(reason);
        }
    });
}

/// Ask a question against the current state, without recording it.
// Cost: O(1) per question (each is a scope lookup or a table probe).
fn ask(key: &InputKey) -> InputValue {
    match key {
        InputKey::ImportedFunction(name) => {
            InputValue::Bool(crate::parser::is_imported_function(name))
        }
        InputKey::UserDeclaredType(name) => {
            InputValue::Bool(crate::parser::is_user_declared_type(name))
        }
        InputKey::UserDeclaredEnumValue(name) => {
            InputValue::Bool(crate::parser::is_user_declared_enum_value(name))
        }
        InputKey::ImportedValueTerm(name) => {
            InputValue::Bool(crate::parser::is_imported_value_term(name))
        }
        InputKey::LanguageVersionStartsWith(prefix) => {
            InputValue::Bool(crate::parser::current_language_version_starts_with(prefix))
        }
        InputKey::UnameConst(name) => {
            InputValue::Int(crate::compile_shared::uname_const_value(name))
        }
        InputKey::NoUserInfixDecls => InputValue::Bool(
            crate::jit_flag::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) == 0,
        ),
        InputKey::StaticOuterObserved => {
            InputValue::Bool(crate::parser::static_outer_latch::static_outer_observed())
        }
        InputKey::SucceedObserved => {
            InputValue::Bool(crate::parser::succeed_latch::succeed_observed())
        }
        InputKey::BlockImportedVars { module, tags } => InputValue::Text(
            super::Compiler::block_imported_vars_fingerprint(module, tags),
        ),
    }
}

// Cost: O(1) plus the recording probe.
fn ask_and_record(key: InputKey) -> InputValue {
    let value = ask(&key);
    record(key, value.clone());
    value
}

/// Recorded `parser::is_imported_function`.
pub fn is_imported_function(name: &str) -> bool {
    matches!(
        ask_and_record(InputKey::ImportedFunction(name.to_string())),
        InputValue::Bool(true)
    )
}

/// Recorded `parser::is_user_declared_type`.
pub fn is_user_declared_type(name: &str) -> bool {
    matches!(
        ask_and_record(InputKey::UserDeclaredType(name.to_string())),
        InputValue::Bool(true)
    )
}

/// Recorded `parser::is_user_declared_enum_value`.
pub fn is_user_declared_enum_value(name: &str) -> bool {
    matches!(
        ask_and_record(InputKey::UserDeclaredEnumValue(name.to_string())),
        InputValue::Bool(true)
    )
}

/// Recorded `parser::is_imported_value_term`.
pub fn is_imported_value_term(name: &str) -> bool {
    matches!(
        ask_and_record(InputKey::ImportedValueTerm(name.to_string())),
        InputValue::Bool(true)
    )
}

/// Recorded `parser::current_language_version_starts_with`.
pub fn current_language_version_starts_with(prefix: &str) -> bool {
    matches!(
        ask_and_record(InputKey::LanguageVersionStartsWith(prefix.to_string())),
        InputValue::Bool(true)
    )
}

/// Recorded "no user infix operator is registered in this process".
pub fn no_user_infix_decls() -> bool {
    matches!(
        ask_and_record(InputKey::NoUserInfixDecls),
        InputValue::Bool(true)
    )
}

/// Recorded `parser::static_outer_latch::static_outer_observed`.
// Cost: O(1) plus the recording probe.
pub fn static_outer_observed() -> bool {
    matches!(
        ask_and_record(InputKey::StaticOuterObserved),
        InputValue::Bool(true)
    )
}

/// Recorded `parser::succeed_latch::succeed_observed`.
// Cost: O(1) plus the recording probe.
pub fn succeed_observed() -> bool {
    matches!(
        ask_and_record(InputKey::SucceedObserved),
        InputValue::Bool(true)
    )
}

/// Recorded `nqp_ops_sys::uname_const_value`.
pub fn uname_const_value(name: &str) -> Option<i64> {
    match ask_and_record(InputKey::UnameConst(name.to_string())) {
        InputValue::Int(v) => v,
        InputValue::Bool(_) | InputValue::Text(_) => None,
    }
}

/// Record that the compile read the parse-time scan of `module` for what a
/// `use` of it with `tags` binds in its block.
// Cost: O(v), v = the module's exported variables.
pub fn note_block_imported_vars(module: &str, tags: &[String]) {
    let recording = RECORDING.with(|r| r.borrow().is_some());
    if recording {
        ask_and_record(InputKey::BlockImportedVars {
            module: module.to_string(),
            tags: tags.to_vec(),
        });
    }
}

/// The process environment the compiler reads once and keeps
/// (`MUTSU_NO_SHADOW_SLOTS`, `MUTSU_CONST_FOLD`, `MUTSU_SLOT_READ_FILTER`,
/// `MUTSU_TRIR`, which decides whether routines get typed chunks, and
/// `MUTSU_GIVEN_FLATTEN`, and ADR-9291's `MUTSU_NQP_TYPED_OPS`,
/// `MUTSU_NQP_WHILE_LOOP` and `MUTSU_BIND_LOCAL_SLOT`, and `MUTSU_CALL_FRAME`,
/// which turns typed chunks off), as one string a cache entry is keyed on.
// Cost: O(1) (nine environment reads).
pub fn environment_fingerprint() -> String {
    let var = |name: &str| std::env::var(name).unwrap_or_else(|_| "\u{0}".to_string());
    format!(
        "{}|{}|{}|{}|{}|{}|{}|{}|{}",
        var("MUTSU_NO_SHADOW_SLOTS"),
        var("MUTSU_CONST_FOLD"),
        var("MUTSU_SLOT_READ_FILTER"),
        var("MUTSU_TRIR"),
        var("MUTSU_GIVEN_FLATTEN"),
        var("MUTSU_NQP_TYPED_OPS"),
        var("MUTSU_NQP_WHILE_LOOP"),
        var("MUTSU_BIND_LOCAL_SLOT"),
        var("MUTSU_CALL_FRAME")
    )
}

#[cfg(test)]
#[path = "compile_inputs_tests.rs"]
mod tests;
