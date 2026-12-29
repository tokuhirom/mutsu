//! The error a `BEGIN`/`CHECK` region reports for an exception that escapes it
//! (#9927), worded and typed as rakudo's `X::Comp::BeginTime`.

use super::*;
use crate::compile_time_loader::TraitTarget;
use crate::runtime::undeclared_routines::{
    missing_operator, undeclared_callee, undeclared_routine_error,
};
use crate::value::RuntimeErrorCode;
use crate::value::ValueMap;

impl Interpreter {
    /// The error for `inner`, which left the BEGIN-time region `phaser`
    /// (`BEGIN` or `CHECK`).
    ///
    /// A routine the region itself calls before its declaration is reported as
    /// the undeclared routine it is at that point of the compile (found by
    /// `undeclared_routines::check_begin_time_order`); one that a routine it
    /// calls needs is wrapped like any other exception.
    // Cost: O(m), m = length of the exception's message, plus a user `message`.
    pub(super) fn begin_time_error(&mut self, inner: RuntimeError, phaser: &str) -> RuntimeError {
        if inner.cold.as_ref().is_some_and(|c| c.declaration_error) {
            return inner;
        }
        let line = i64::from(self.current_source_line().unwrap_or(0));
        // The check of an `is default(...)` value belongs to the declaration;
        // no `BEGIN` of the program raised it.
        if Self::is_default_type_refusal(&inner) {
            let source = crate::unit_source_text::innermost_source();
            return crate::runtime::type_name_place::place_type_name(inner, source.as_deref());
        }
        if missing_operator(&inner).is_some_and(|name| !self.begin_time_hides(name)) {
            return inner;
        }
        if let Some(early) = &self.control.early_routine_use {
            let callee = undeclared_callee(&inner);
            let early_error = early.error(None);
            if callee.as_deref() == Some(early.name.as_str())
                || early.as_value && inner.message == early_error.message
            {
                return early.error(crate::unit_source_text::innermost_source().as_deref());
            }
        }
        let inner = match undeclared_callee(&inner) {
            Some(name) => {
                let suggestions = self.types.suggest_routine_names(&name);
                undeclared_routine_error(&name, line, suggestions)
            }
            None => inner,
        };
        let mut exception = inner.exception_value_with_backtrace(|| None);
        let message = self
            .exception_message_text(&exception)
            .unwrap_or_else(|| inner.message.to_string());
        let mut type_name = crate::value::what_type_name(&exception);
        // rakudo mixes `X::Comp` into what escapes a `BEGIN`, not a `CHECK`.
        if phaser == "BEGIN"
            && let Some(mixed) = self.with_comp_role(&exception)
        {
            exception = mixed;
            type_name.push_str("+{X::Comp}");
        }
        let file = self.current_source_file();
        let mut error = begin_time_exception(exception, &type_name, phaser, &message, line, file);
        if let Some(source) = crate::unit_source_text::innermost_source() {
            crate::runtime::type_name_place::place_begin_time(&mut error, &source);
        }
        error
    }

    /// `err`, which left the argument of a trait of `target`: the exception
    /// the argument died of, which rakudo wraps in no `X::Comp::BeginTime`.
    // Cost: O(s) plus a mixin, s = length of the unit's source.
    pub(crate) fn trait_argument_error(
        &mut self,
        err: RuntimeError,
        target: &TraitTarget,
    ) -> RuntimeError {
        let Some(ValueView::Instance {
            class_name,
            attributes,
            ..
        }) = err.exception.as_deref().map(Value::view)
        else {
            return err;
        };
        if class_name != crate::sym!("X::Comp::BeginTime") {
            return err;
        }
        let Some(raised) = attributes.as_map().get("exception").cloned() else {
            return err;
        };
        // `begin_time_error` mixed `X::Comp` into it.
        let raised = crate::value::rat_parts::unwrap_mixin(raised);
        let mut own = RuntimeError::from_exception_value(raised.clone());
        own.set_code(Some(RuntimeErrorCode::ParseGeneric));
        if let Some(message) = self.exception_message_text(&raised) {
            own.message = message.into();
        }
        let TraitTarget::Attribute(name) = target else {
            return own;
        };
        own.set_line(err.line());
        if let Some(source) = crate::unit_source_text::innermost_source() {
            crate::runtime::type_name_place::place_word(&mut own, &source, &[name]);
        }
        self.as_compile_error(own, &raised)
    }

    /// The error for the `BEGIN`-time region of `code` that starts at `start`
    /// when it reads a `&name` no routine has yet: rakudo looks the routine up
    /// as it compiles the region, so nothing of it runs.
    // Cost: O(1) in a unit without such a use, else O(c), c = ops of the region
    // and of the closures of `code`.
    pub(super) fn early_value_error(
        &self,
        code: &CompiledCode,
        start: usize,
    ) -> Option<RuntimeError> {
        let early = self.control.early_routine_use.as_ref()?;
        if !early.is_initializer_value() {
            return None;
        }
        let region = code.ops.get(start..)?;
        let end = region
            .iter()
            .position(|op| matches!(op, OpCode::CheckPhaserEnd))?;
        region[..end]
            .iter()
            .any(|op| reads_code_var(code, op, &early.name))
            .then(|| early.error(crate::unit_source_text::innermost_source().as_deref()))
    }

    /// `err` of a class declaration: rakudo composes the class while it
    /// compiles, so what the composition refuses (`X::Role::…`) is a compile
    /// error there and does `X::Comp`. Any other error is returned as it is.
    // Cost: O(1) for another error, else as a mixin.
    pub(super) fn composition_error_at_compile_time(
        &mut self,
        mut err: RuntimeError,
        class: &str,
    ) -> RuntimeError {
        let Some(exception) = err.exception.as_deref().cloned() else {
            return err;
        };
        let ValueView::Instance { class_name, .. } = exception.view() else {
            return err;
        };
        let class_name = class_name.as_str();
        let source = crate::unit_source_text::innermost_source();
        if class_name == "X::InvalidType" {
            if err.line().is_none() {
                err.set_line(self.current_source_line().map(|line| line as usize));
            }
            return crate::runtime::type_name_place::place_type_name(err, source.as_deref());
        }
        if !class_name.starts_with("X::Role::")
            && ![
                "X::Comp::AdHoc",
                "X::Inheritance::Unsupported",
                "X::Composition::NotComposable",
                "X::TypeCheck::Attribute::Default",
            ]
            .contains(&class_name)
        {
            return err;
        }
        err.set_code(Some(RuntimeErrorCode::ParseGeneric));
        if err.line().is_none()
            && let Some(line) = self.current_source_line()
        {
            err.set_line(Some(line as usize));
        }
        let shown = crate::value::user_facing_type_name(class);
        let err = crate::runtime::type_name_place::place_type_name(err, source.as_deref());
        let err =
            crate::runtime::type_name_place::place_composed_class(err, &shown, source.as_deref());
        self.as_compile_error(err, &exception)
    }

    /// `err`, which left an argument of `role` (`R[f()]`) in the declaration of
    /// a class: a compile error at the role, like
    /// [`Self::enum_error_at_compile_time`].
    // Cost: O(s) plus a mixin, s = length of the unit's source.
    pub(crate) fn role_argument_error_at_compile_time(
        &mut self,
        mut err: RuntimeError,
        role: &str,
    ) -> RuntimeError {
        if err.column().is_some() || err.control.is_some() {
            return err;
        }
        let exception = err.exception_value_with_backtrace(|| None);
        err.exception = Some(Box::new(exception.clone()));
        err.set_code(Some(RuntimeErrorCode::ParseGeneric));
        err.set_line(self.current_source_line().map(|line| line as usize));
        if let Some(source) = crate::unit_source_text::innermost_source() {
            let (base, arguments) = role.split_at(role.find('[').unwrap_or(role.len()));
            let base = crate::value::user_facing_type_name(base);
            let written = format!("{base}{arguments}");
            crate::runtime::type_name_place::place_word(&mut err, &source, &[&written]);
        }
        self.as_compile_error(err, &exception)
    }

    /// `err`, which left the values of an enum: rakudo computes them while it
    /// compiles the declaration, so it is a compile error at the `enum`.
    // Cost: O(s) plus a mixin, s = length of the unit's source.
    pub(super) fn enum_error_at_compile_time(&mut self, mut err: RuntimeError) -> RuntimeError {
        if err.column().is_some() || err.control.is_some() {
            return err;
        }
        let exception = err.exception_value_with_backtrace(|| None);
        err.exception = Some(Box::new(exception.clone()));
        err.set_code(Some(RuntimeErrorCode::ParseGeneric));
        // The value's own position is not the declaration's.
        err.set_line(self.current_source_line().map(|line| line as usize));
        if let Some(source) = crate::unit_source_text::innermost_source() {
            // Behind an unknown role's name, or at the declaration.
            err = crate::runtime::type_name_place::place_type_name(err, Some(&source));
            crate::runtime::type_name_place::place_word(&mut err, &source, &["enum"]);
        }
        self.as_compile_error(err, &exception)
    }

    /// `err`, the refusal `exception` of a declaration, as the error of a
    /// compilation: it does `X::Comp` and names the unit.
    // Cost: O(c) plus a mixin, c = classes in the exception's MRO.
    fn as_compile_error(&mut self, err: RuntimeError, exception: &Value) -> RuntimeError {
        // The unit is named as its `$?FILE` spells it (`EVAL_0`).
        let mut err = self.name_check_time_unit(err);
        if let Some(mixed) = self.with_comp_role(exception) {
            // The mixin initializes the role's own attributes: the position is
            // stored on them again.
            let file = self.env().get("?FILE").cloned();
            if let Err(failed) = self.stamp_comp_exception(exception, &mixed, file.as_ref()) {
                return failed;
            }
            err.exception = Some(Box::new(mixed));
        }
        err
    }

    /// `exception` with `X::Comp` mixed in, or `None` when it does that role.
    // Cost: O(c) plus a mixin, c = classes in its MRO.
    fn with_comp_role(&mut self, exception: &Value) -> Option<Value> {
        if self.exception_does_comp(exception) {
            return None;
        }
        let comp = Value::package(crate::sym!("X::Comp"));
        self.eval_does_values(exception.clone(), comp).ok()
    }

    /// Whether `exception` does `X::Comp` already, by its class or a mixin.
    // Cost: O(c), c = classes in its MRO.
    fn exception_does_comp(&mut self, exception: &Value) -> bool {
        exception.does_check("X::Comp")
            || self
                .type_matches_value_checked("X::Comp", exception)
                .unwrap_or(false)
    }
}

/// Whether `op` of `code` reads the routine `name` as a value, or makes a
/// closure that does.
// Cost: O(1), for a closure O(c), c = its ops and those of its closures.
fn reads_code_var(code: &CompiledCode, op: &OpCode, name: &str) -> bool {
    match op {
        OpCode::GetCodeVar(name_idx)
        | OpCode::GetCodeVarLocal { name_idx, .. }
        | OpCode::CallOnCodeVar { name_idx, .. } => {
            code.constants
                .get(*name_idx as usize)
                .and_then(Value::as_str)
                == Some(name)
        }
        _ => CompiledCode::op_closure_code_idxs(op)
            .filter_map(|idx| code.closure_compiled_codes.get(idx as usize))
            .any(|nested| nested.ops.iter().any(|op| reads_code_var(nested, op, name))),
    }
}

/// `X::Comp::BeginTime` for `exception`, of the type shown as `type_name`,
/// which left the region `phaser` at `line`.
// Cost: O(m), m = length of `message`.
pub(crate) fn begin_time_exception(
    exception: Value,
    type_name: &str,
    phaser: &str,
    message: &str,
    line: i64,
    file: Option<String>,
) -> RuntimeError {
    let use_case = format!("evaluating a {phaser}");
    let text = format!("An exception {type_name} occurred while {use_case}:\n{message}");
    let mut attrs = ValueMap::default();
    attrs.insert("message".to_string(), Value::str(text));
    attrs.insert("exception".to_string(), exception);
    attrs.insert("use-case".to_string(), Value::str(use_case));
    attrs.insert("line".to_string(), Value::int(line));
    attrs.insert("is-compile-time".to_string(), Value::TRUE);
    if let Some(file) = file {
        attrs.insert("filename".to_string(), Value::str(file));
    }
    let mut error = RuntimeError::typed("X::Comp::BeginTime", attrs);
    error.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        error.set_line(Some(line as usize));
    }
    error
}
