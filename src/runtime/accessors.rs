use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    pub(crate) const FAILURE_ORIGIN_BACKTRACE_ATTR: &'static str = "failure-origin-backtrace";




    /// Whether `spec` is `Enum::Key`, a key of a declared enum.
    // Cost: O(e + v), e = declared enums, v = variants of the named enum.
    fn qualified_enum_value_spec(&self, spec: &str) -> bool {
        let Some((enum_name, key)) = crate::qualified::split_qualified(Symbol::intern(spec)) else {
            return false;
        };
        let (enum_name, key) = (enum_name.as_str(), key.as_str());
        self.resolve_bareword_type_name(enum_name)
            .filter(|r| self.types.registry().enum_types.contains_key(r))
            .or_else(|| self.types.enum_registry_name(enum_name))
            .and_then(|resolved| {
                self.types.registry()
                    .enum_types
                    .get(&resolved)
                    .map(|variants| variants.iter().any(|(k, _)| k == key))
            })
            .unwrap_or(false)
    }

    pub(crate) fn is_definite_return_spec(&self, spec: &str) -> bool {
        let s = spec.trim();
        if s.is_empty() {
            return false;
        }
        // A NUL only occurs in the registry identity of a lexical type
        // (`M::C\0<decl-id>:D`), which a return constraint carries once it
        // has been resolved. It names a type, never a value expression, and
        // must not be handed to EVAL (#14145).
        if s.contains('\u{0}') {
            return false;
        }
        // Coercion types like Str(Numeric:D) or Foo:D() are type constraints, not definite returns
        if s.contains('(') && s.ends_with(')') {
            return false;
        }
        // Parameterized types like Positional[Int] or Array[Str] are type
        // constraints, not definite return-value expressions.
        if s.contains('[') && s.ends_with(']') {
            return false;
        }
        // `::?CLASS` / `::?ROLE` (also with a smiley) name a type; a role method
        // keeps the pseudo-type until a pun or a consuming class gives it a meaning.
        if s.starts_with("::?CLASS") || s.starts_with("::?ROLE") {
            return false;
        }
        if return_spec_scalar_name(s).is_some() {
            return true;
        }
        if matches!(s, "Nil" | "True" | "False" | "Empty" | "pi" | "IterationEnd") {
            return true;
        }
        if s.starts_with('\"')
            || s.starts_with('\'')
            || s.chars().next().is_some_and(|c| c.is_ascii_digit())
            || (s.starts_with('-') && s[1..].chars().next().is_some_and(|c| c.is_ascii_digit()))
        {
            return true;
        }
        // A core type with a smiley (`--> Bool:D`) is a type constraint. Decide it
        // before the registry probes below: `has_type` and the alias-chain walk
        // cost ~12k instructions per call, and a routine pays this at entry and
        // again when it returns.
        if let Some(base) = s.strip_suffix(":D").or_else(|| s.strip_suffix(":U"))
            && crate::runtime::utils::is_known_type_constraint(base)
        {
            return false;
        }
        if crate::runtime::utils::is_known_type_constraint(s)
            || self.has_type(s)
            || self.is_type_alias_constant(s)
        {
            return false;
        }
        // A qualified enum value (`--> Precedence::Termlike`) is a definite
        // return of that value, like its bare spelling below.
        if crate::qualified::is_qualified_str(s)
            && (self
                .env
                .get(s)
                .is_some_and(|v| matches!(v.view(), ValueView::Enum { .. }))
                || crate::qualified::split_qualified(Symbol::intern(s)).is_some_and(|(enum_name, value)| {
                    let (enum_name, value) = (enum_name.as_str(), value.as_str());
                    // The enum may be registered under its package-qualified
                    // name (declared inside `unit module M`).
                    self.types.enum_registry_name(enum_name).is_some_and(|resolved| {
                        self.types.registry()
                            .enum_types
                            .get(&resolved)
                            .is_some_and(|variants| variants.iter().any(|(k, _)| k == value))
                    })
                }))
        {
            return true;
        }
        if let Some(base) = s.strip_suffix(":D").or_else(|| s.strip_suffix(":U"))
            && (crate::runtime::utils::is_known_type_constraint(base) || self.has_type(base))
        {
            return false;
        }
        // An uppercase spec naming a known enum VALUE (`--> B` where
        // `enum E <A B C>`) is a definite return of that value, not a type
        // constraint named `B` (#8022) -- must agree with the compiler's
        // twin check in `Compiler::is_definite_return_spec`, which consults
        // the parser's enum-value registry instead (no interpreter access
        // there); this checks the actual runtime enum-key namespace.
        if crate::builtin_enum_consts::is_variant(s)
            || crate::runtime::utils::is_qualified_builtin_enum_value(s)
            || self.enum_bare_value(s).is_some()
        {
            return true;
        }
        // The bare spelling of a value of an enum declared in a module the
        // caller did not import it from (`--> Comma` in `Precedence`'s own
        // module): the caller's bare-name namespace does not hold it, the
        // registry does.
        if s.chars().next().is_some_and(|c| c.is_ascii_uppercase())
            && !crate::qualified::is_qualified_str(s)
            && self.types.sole_enum_with_variant(s).is_some()
        {
            return true;
        }
        // A qualified spelling (`--> Precedence::Termlike`) of a value of a
        // declared enum is the same definite return as the bare key.
        if self.qualified_enum_value_spec(s) {
            return true;
        }
        // A declared `constant` named by an uppercase identifier (`constant K
        // = 42; sub f(--> K) {...}`) is a definite return of its value, as in
        // rakudo, not a type constraint named `K`.
        if s.chars().next().is_some_and(|c| c.is_ascii_uppercase())
            && s.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
            && (self.constant_marker_visible(s) || self.constant_marker_visible(&format!("\\{s}")))
        {
            return true;
        }
        if s.chars().next().is_some_and(|c| c.is_ascii_uppercase())
            && s.chars()
                .all(|c| c.is_ascii_alphanumeric() || c == ':' || c == '_')
        {
            return false;
        }
        // A package-qualified name is a type whatever case its first segment
        // has: a routine's return type is resolved to its declaring package
        // (`static::Types::Fact`) before this runs.
        if crate::qualified::is_qualified_str(s)
            && s.chars()
                .all(|c| c.is_ascii_alphanumeric() || c == ':' || c == '_' || c == '-')
        {
            return false;
        }
        true
    }


    /// The error an *unhandled* Failure throws when it explodes (sunk, or
    /// rendered by `say`): its exception, with the fail site's frames as the
    /// thrown backtrace. `Ok` for a handled Failure and for any other value.
    // Cost: O(1), plus O(b) to copy the origin backtrace text, b = its length.
    pub(crate) fn unhandled_failure_error(v: &Value) -> Result<(), RuntimeError> {
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = v.view()
            && crate::value::failure_class::is_failure_class(class_name)
        {
            // The one "is this Failure handled?" answer (`.handled`, method-call
            // explosion and sinking all ask it): `.so`/`.Bool`/`.handled = True`
            // record it by instance id, which the `handled` attribute alone misses.
            if !v.is_failure_handled()
                && let Some(ex) = attributes.as_map().get(crate::sym!("exception")).cloned()
            {
                if super::exception_control::is_hand_built_control(&ex) {
                    return Err(super::exception_control::no_control_handler());
                }
                let ex = super::promise_errors::promise_cause_value(ex);
                let mut err = RuntimeError::new(ex.to_string_value());
                // Keep the Failure's origin separate from its unthrown exception.
                if let Some(orig) = attach_failure_origin_on_throw(
                    &ex,
                    attributes
                        .as_map()
                        .get(Self::FAILURE_ORIGIN_BACKTRACE_ATTR),
                ) {
                    err.set_failure_original_backtrace(Some(orig));
                }
                err.exception = Some(Box::new(ex));
                // A Failure that throws is handled from then on.
                v.mark_failure_handled();
                return Err(err);
            }
        }
        Ok(())
    }


    /// The `.text` of a `Backtrace` stored on an exception instance's
    /// `backtrace` attribute, if present and non-empty.
    pub(crate) fn exception_backtrace_text(exception: &Value) -> Option<String> {
        // A role mixed into an exception (`X::AdHoc+{X::Promise::Broken}`)
        // wraps the instance in a `Mixin`; the `backtrace` attribute still
        // lives on the instance underneath, so look through the wrapper.
        if let ValueView::Mixin(inner, _) = exception.view() {
            return Self::exception_backtrace_text(inner);
        }
        let ValueView::Instance { attributes, .. } = exception.view() else {
            return None;
        };
        let bt = attributes.as_map().get(crate::sym!("backtrace")).cloned()?;
        let ValueView::Instance {
            attributes: bta, ..
        } = bt.view()
        else {
            return None;
        };
        let text = bta.as_map().get(crate::sym!("text")).map(|v| v.to_string_value())?;
        (!text.is_empty()).then_some(text)
    }

    pub(crate) fn failure_to_runtime_error_if_unhandled(
        &self,
        value: &Value,
    ) -> Option<RuntimeError> {
        self.failure_to_runtime_error(value, false)
    }

    /// The error of the value a protected block ends with, when that is an
    /// unhandled Failure. A routine that returns its `$` parameter hands out
    /// the parameter's read-only Scalar, which is looked through (#24150).
    // Cost: O(1).
    pub(crate) fn trailing_failure_error(&self, value: &Value) -> Option<RuntimeError> {
        if value.is_container_ref() {
            self.failure_to_runtime_error(&value.deref_container(), false)
        } else {
            self.failure_to_runtime_error(value, false)
        }
    }

    /// The error of the first Failure among the elements of the slice on top
    /// of the VM stack (`OpCode::FatalizeSlice`).
    // Cost: O(k), k = the elements of the slice.
    pub(crate) fn slice_failure_error(&self) -> Option<RuntimeError> {
        let (items, _) = self.stack.last()?.as_array()?;
        items
            .iter()
            .find_map(|item| self.element_failure_error(item))
    }

    /// The error of an element that is a Failure, its container looked through.
    // Cost: O(1).
    pub(crate) fn element_failure_error(&self, item: &Value) -> Option<RuntimeError> {
        if item.is_container_ref() {
            self.failure_to_runtime_error(&item.deref_container(), true)
        } else {
            self.failure_to_runtime_error(item, true)
        }
    }

    /// The error a `Failure` value throws, or `None` for anything else. A
    /// handled Failure counts only when `include_handled` is set: rakudo's
    /// `FATALIZE(Failure:D)` throws it anyway, while sinking one or reaching
    /// the end of a `try` skips it (#18624).
    // Cost: O(1) — a tag probe for a non-Failure.
    pub(crate) fn failure_to_runtime_error(
        &self,
        value: &Value,
        include_handled: bool,
    ) -> Option<RuntimeError> {
        // The class is read off a plain `Instance` by a tag probe: almost
        // every sunk value is something else, which `view()` would decode,
        // and a lazy Match (never a Failure) is not materialized by the
        // per-capture `~$match` path.
        if !value
            .plain_instance_class()
            .is_some_and(crate::value::failure_class::is_failure_class)
        {
            return None;
        }
        let ValueView::Instance { attributes, .. } = value.view() else {
            return None;
        };
        if !include_handled && value.is_failure_handled() {
            return None;
        }
        if include_handled {
            // `$failure.exception.throw`: the frames are the throw's own, not
            // those of the `fail`.
            let exception = attributes.as_map().get(crate::sym!("exception")).cloned();
            if let Some(exception) = exception {
                if let ValueView::Instance { attributes, .. } = exception.view()
                    && attributes.contains_key("backtrace")
                {
                    attributes.with_map_mut(|map| {
                        map.remove("backtrace");
                    });
                }
                return Some(failure_value_to_error(&exception, None));
            }
        }
        value.mark_failure_handled();
        if let Some(exception) = attributes.as_map().get(crate::sym!("exception")) {
            return Some(failure_value_to_error(
                exception,
                attributes.as_map().get(Self::FAILURE_ORIGIN_BACKTRACE_ATTR),
            ));
        }
        Some(RuntimeError::new("Failed"))
    }

    pub(crate) fn fail_error_to_failure_value(&self, err: &RuntimeError) -> Value {
        let exception = err.exception_value();
        let mut failure_attrs = std::collections::HashMap::new();
        // A soft Failure has not thrown its exception. Move the structured
        // fail-site Backtrace onto the Failure so a later sink can restore it.
        let structured_origin = if err.is_fail() {
            match exception.view() {
                ValueView::Instance { attributes, .. } => {
                    let mut map = attributes.to_map();
                    let backtrace = map.remove("backtrace");
                    if backtrace.is_some() {
                        attributes.commit_attrs(map);
                    }
                    backtrace
                }
                _ => None,
            }
        } else {
            None
        };
        failure_attrs.insert("exception".to_string(), exception);
        if let Some(origin) = structured_origin {
            failure_attrs.insert(Self::FAILURE_ORIGIN_BACKTRACE_ATTR.to_string(), origin);
        } else if let Some(origin) = err.failure_original_backtrace() {
            failure_attrs.insert(
                Self::FAILURE_ORIGIN_BACKTRACE_ATTR.to_string(),
                Value::str_from(origin),
            );
        }
        // When UNDO phasers ran for this fail, the Failure is marked as handled
        // (Raku semantics: UNDO acts as a handler, so sinking the Failure won't throw).
        failure_attrs.insert("handled".to_string(), Value::truth(err.fail_handled));
        let failure = Value::make_instance(crate::sym!("Failure"), failure_attrs);
        // Register in the pending failure registry for $!.pending support
        if let ValueView::Instance { id, .. } = failure.view() {
            crate::value::register_pending_failure(id, failure.clone());
        }
        failure
    }

    pub(crate) fn malformed_return_value_error(&self, value: &Value, spec: &str) -> RuntimeError {
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = value.view()
            && crate::value::failure_class::is_failure_class(class_name)
            && let Some(ex) = attributes.as_map().get(crate::sym!("exception"))
        {
            return failure_value_to_error(
                ex,
                attributes.as_map().get(Self::FAILURE_ORIGIN_BACKTRACE_ATTR),
            );
        }
        // rakudo names both the returned value and the pinned return value here
        // ("Cannot return 27 with .return when return value 42 is already
        // specified in the signature"), and roast matches the exception's
        // `payload` against the pinned value. The bare "Malformed return value"
        // this used to raise carried neither, so a `payload => /42/` matcher had
        // nothing to find (roast S32-exceptions/misc2.t).
        let message = format!(
            "Cannot return {} with .return when return value {} is already specified in the signature",
            value.to_string_value(),
            spec.trim()
        );
        let mut err = RuntimeError::new(message.to_string());
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(message.clone()));
        attrs.insert("payload".to_string(), Value::str(message));
        err.exception = Some(Box::new(Value::make_instance(
            crate::sym!("X::AdHoc"),
            attrs,
        )));
        err
    }



    pub(crate) fn evaluate_definite_return_value(&mut self, spec: &str) -> Result<Value, RuntimeError> {
        if let Some(name) = return_spec_scalar_name(spec) {
            return Ok(self.env.get(&name).cloned().unwrap_or(Value::NIL));
        }
        let s = spec.trim();
        // Constant specs are by far the common case (`--> Nil` on every
        // mutating routine) and run once per RETURN: construct them directly
        // instead of paying a full string EVAL (whose setup snapshots the
        // entire class registry) on every call.
        match s {
            "Nil" => return Ok(Value::NIL),
            "True" => return Ok(Value::TRUE),
            "False" => return Ok(Value::FALSE),
            "Empty" => return Ok(Value::slip_arc(std::sync::Arc::new(vec![]))),
            "pi" => return Ok(Value::num(std::f64::consts::PI)),
            _ => {}
        }
        if s.chars()
            .next()
            .is_some_and(|c| c.is_ascii_digit() || c == '-')
            && let Ok(i) = s.parse::<i64>()
        {
            return Ok(Value::int(i));
        }
        // A plain single-quoted string with no escape (`--> ''`, `--> 'x'`):
        // its value is the text between the quotes. Without this, each return
        // of one ran a full string EVAL (`RakuAST::Deparse`'s empty-body
        // candidates did, ~1.1G instructions over three rounds of six snippets).
        // A backslash (`'\0'`, `'a\'b'`) keeps the EVAL path.
        if let Some(text) = s.strip_prefix('\'').and_then(|t| t.strip_suffix('\''))
            && !text.contains(['\\', '\''])
        {
            return Ok(Value::str(text.to_string()));
        }
        // A user-declared enum value (`--> B`, #8022): read directly out of
        // the enum-key bare-name namespace rather than through `eval_eval_string`
        // below. `EVAL` compiles a fresh compilation unit and does not resolve
        // an enum's bare key from the enclosing scope the way ordinary
        // bareword resolution does, so routing this through it would still
        // answer "Undeclared name" for the exact case this discriminator
        // exists to serve.
        if let Some(v) = self.enum_bare_value(s) {
            return Ok(v.clone());
        }
        // A qualified spelling (`--> Precedence::Termlike`) of a value of an enum
        // declared in a module: EVAL does not see the module's scope either, so
        // build the value from the registry's variant list.
        if !crate::qualified::is_qualified_str(s)
            && s.chars().next().is_some_and(|c| c.is_ascii_uppercase())
            && let Some((resolved, index)) = self.types.sole_enum_with_variant(s)
            && let Some((_, val)) = self
                .types.registry()
                .enum_types
                .get(&resolved)
                .and_then(|variants| variants.get(index))
        {
            return Ok(Value::enum_parts(
                Symbol::intern(&resolved),
                Symbol::intern(s),
                val.clone(),
                index,
            ));
        }
        if let Some((enum_name, key)) = crate::qualified::split_qualified(Symbol::intern(s))
            && let (enum_name, key) = (enum_name.as_str(), key.as_str())
            && let Some(resolved) = self
                .resolve_bareword_type_name(enum_name)
                .filter(|r| self.types.registry().enum_types.contains_key(r))
                .or_else(|| self.types.enum_registry_name(enum_name))
            && let Some((index, (_, val))) = self
                .types.registry()
                .enum_types
                .get(&resolved)
                .and_then(|variants| variants.iter().enumerate().find(|(_, (k, _))| k == key))
        {
            return Ok(Value::enum_parts(
                Symbol::intern(&resolved),
                Symbol::intern(key),
                val.clone(),
                index,
            ));
        }
        self.eval_eval_string(s)
    }

    /// Sink a routine's return value when its return spec is a definite
    /// value (`--> Nil`, `--> 42`): run a lazy list or an unconsumed Seq for
    /// its side effects.
    // Cost: O(1) unless the value is lazy; then the forced elements.
    pub(crate) fn sink_for_definite_return(&mut self, value: &Value) -> Result<(), RuntimeError> {
        match value.view() {
            ValueView::LazyList(list) => {
                self.force_lazy_list(&list)?;
                Ok(())
            }
            // ADR-0058: `.map`/`.grep` return a not-yet-run `Seq` whose callback
            // fires on first consumption. A plain `Deref` read sees the empty
            // seed and never triggers it, so a routine whose tail is a bare `.map` and whose
            // `--> Nil`/etc. return spec forces a sink (as `OpCode::SinkPop`
            // does for an ordinary sunk statement) must drain it the same way
            // here, or the callback's side effects are silently dropped.
            ValueView::Seq(body) if body.needs_touch() => {
                let body = std::sync::Arc::clone(&body);
                self.sink_seq_body(&body)?;
                Ok(())
            }
            // Sinking a List or an Array sinks the container, not its
            // elements: rakudo leaves an unrun `.map` held in one alone (a
            // routine ending in `@a.push(...)` under `--> Nil` returned the
            // whole array and walked it on every call).
            _ => Ok(()),
        }
    }

    pub(crate) fn prepare_definite_return_slot(&mut self, return_spec: Option<&str>) {
        let Some(spec) = return_spec else {
            return;
        };
        if !self.is_definite_return_spec(spec) {
            return;
        }
        if let Some(name) = return_spec_scalar_name(spec) {
            self.env.insert(name, Value::NIL);
        }
    }

    /// Create an X::TypeCheck::Return exception.
    ///
    /// Shared with the positional-light call path, which enforces a fast return
    /// type itself: raising a bare `RuntimeError` there made
    /// `throws-like ..., X::TypeCheck::Return` fail whenever a routine with a
    /// return type reached that path (roast/S02-types/type.t, #7573).
    pub(crate) fn throw_type_check_return(&mut self, expected: &str, got: &Value) -> RuntimeError {
        let got_type = match got.view() {
            ValueView::Package(_) => display_type_name(got),
            _ => crate::runtime::utils::got_type_name(got).to_string(),
        };
        // Rakudo names a container (List, Hash, object) by its `.raku`; a
        // scalar keeps the plain rendering below.
        let got_gist = match got.view() {
            ValueView::Array(..)
            | ValueView::Hash(..)
            | ValueView::Instance { .. } => {
                let repr = self.type_check_got_repr(got);
                if repr.is_empty() {
                    display_gist(got)
                } else {
                    repr.strip_prefix('(')
                        .and_then(|r| r.strip_suffix(')'))
                        .unwrap_or(&repr)
                        .to_string()
                }
            }
            _ => display_gist(got),
        };
        let msg = format!(
            "Type check failed for return value; expected {} but got {} ({})",
            crate::runtime::utils::expected_type_display(expected),
            got_type,
            got_gist
        );
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(msg.clone()));
        attrs.insert("got".to_string(), got.clone());
        attrs.insert(
            "expected".to_string(),
            Value::package(Symbol::intern(expected)),
        );
        let exception = Value::make_instance(crate::sym!("X::TypeCheck::Return"), attrs);
        let mut err = RuntimeError::new(msg);
        err.exception = Some(Box::new(exception));
        self.with_complaint(err)
    }



    /// Create an X::Coerce::Impossible exception
    fn throw_coerce_impossible(&self, target: &str, got: &Value) -> RuntimeError {
        let msg = format!(
            "Impossible coercion from '{}' into '{}': no acceptable coercion method found",
            super::utils::value_type_name(got),
            target
        );
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(msg.clone()));
        let exception = Value::make_instance(crate::sym!("X::Coerce::Impossible"), attrs);
        let mut err = RuntimeError::new(msg);
        err.exception = Some(Box::new(exception));
        err
    }

    /// Enforce a return type constraint on a return value.
    /// Handles coercion types like Str(Numeric:D), Foo:D(), and subset types.
    pub(crate) fn enforce_return_type_constraint(
        &mut self,
        spec: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        self.enforce_return_type_constraint_memo(spec, value, None)
    }

    /// [`Self::enforce_return_type_constraint`]; `memo` is `Some` for a spec
    /// a routine's cache resolved in its own scope (ADR-21102 §2.3), which
    /// skips the second capture resolution and, when it holds a key, the
    /// memo key's scope reads.
    pub(crate) fn enforce_return_type_constraint_memo(
        &mut self,
        spec: &str,
        value: Value,
        memo: Option<Option<(crate::symbol::Symbol, bool)>>,
    ) -> Result<Value, RuntimeError> {
        // `--> Mu` admits every value, a container or a `Proxy` included,
        // which is handed back as it is. It is the return type of every type
        // hook in Monad (`method maybe-type(--> Mu)`), so the resolution and
        // the checks below ran on each of those calls to reach this (#17331).
        // A `subset Mu` cannot be declared (the name exists), but the registry
        // is asked rather than assumed.
        if spec == "Mu" && !self.types.is_subset_type_name("Mu") {
            return Ok(value);
        }
        let resolved_spec = if memo.is_some() {
            std::borrow::Cow::Borrowed(spec)
        } else {
            std::borrow::Cow::Owned(self.resolved_type_capture_name(spec))
        };
        let spec: &str = &resolved_spec;
        // An `is rw` routine hands back a CONTAINER (ADR-0059). The return
        // constraint is a claim about the value inside it, and the container
        // itself must survive the check so the caller can still write through
        // — so every check below reads `checked`, and the successful paths
        // return `value`. (roast S06-advanced/return.t: a container holding
        // `Nil` passes `--> Callable:D`, exactly as a plain `Nil` does.)
        let checked = value.deref_container();
        // A `Proxy` is a container too: rakudo checks what its FETCH yields and
        // hands the Proxy itself back, so a write still reaches its STORE
        // (`method m(--> Str) is rw { Proxy.new(...) }`, #10811).
        let checked = if checked.is_proxy_value() {
            self.auto_fetch_proxy(&checked)?
        } else {
            checked
        };
        // Nil and Failure pass through unconditionally
        if checked.is_nil_object() || Self::is_failure_value(&checked) {
            return Ok(value);
        }

        // Check if this is a subset type
        let subset = self.types.registry().subsets.get(spec).cloned();
        if let Some(subset) = subset {
            // For subsets with coercion base types, coerce first then check predicate
            if subset.base.contains('(') && subset.base.ends_with(')') {
                let coerced = self.enforce_coercion_return(&subset.base, checked)?;
                if let Some(ref pred) = subset.predicate {
                    let pred_clone = pred.clone();
                    if !self.check_where_constraint(&pred_clone, &coerced) {
                        return Err(self.throw_type_check_return(spec, &coerced));
                    }
                }
                return Ok(coerced);
            }
            // Non-coercion subset: delegate base + predicate to the standard
            // subset matcher (the `~~` path). The local check_where_constraint
            // only understands callable predicates; a regex `where` (URI's
            // `subset Host of Str where /^ ... $/`) evaluated through it came
            // back false, failing every `--> Host` return while `~~ Host` was
            // True.
            if !self.type_matches_value_checked(spec, &checked)? {
                return Err(self.throw_type_check_return(spec, &checked));
            }
            return Ok(value);
        }

        // Check if this is a coercion type like Str(Numeric:D) or Foo:D()
        // (a coercion produces a fresh value, so the container does not
        // survive it — raku decontainerizes there too).
        if spec.contains('(') && spec.ends_with(')') {
            return self.enforce_coercion_return(spec, checked);
        }

        // A parameterized Positional/Array/List return type checks the array's
        // DECLARED element type strictly: an untyped array does not satisfy
        // `Positional[Int]` even if its current values happen to be Int. (Elsewhere
        // `~~` is lenient for empty/untyped arrays; the return contract is strict.)
        if let Some(open) = spec.find('[')
            && spec.ends_with(']')
            && matches!(&spec[..open], "Positional" | "Array" | "List")
            && matches!(checked.view(), ValueView::Array(..))
        {
            let inner = &spec[open + 1..spec.len() - 1];
            let (inner_base, _) = super::types::strip_type_smiley(inner);
            // A pin names the package's type, whose own name is the plain one.
            let inner_base = inner_base.strip_prefix("CORE::").unwrap_or(inner_base);
            let ok = match self.types.container_type_metadata(&checked) {
                Some(meta) if !meta.value_type.is_empty() => {
                    let (mvt_base, _) = super::types::strip_type_smiley(&meta.value_type);
                    Self::type_matches(inner_base, mvt_base)
                        || inner_base == "Mu"
                        || inner_base == "Any"
                }
                _ => inner_base == "Mu" || inner_base == "Any",
            };
            if !ok {
                return Err(self.throw_type_check_return(spec, &checked));
            }
            return Ok(value);
        }

        // `--> int` takes no type object, whose matcher admits one.
        if matches!(checked.view(), ValueView::Package(_))
            && super::native_types::is_native_array_element_type(spec)
        {
            return Err(self.throw_type_check_return(spec, &checked));
        }

        // Plain type constraint (e.g., Str, Int:D). An imported short name of
        // a parameterized type (`--> Maybe[Int]` with `Definitely::Maybe`
        // exported) is matched under the name it was declared with, which is
        // what the value's mixin records; a smartmatch evaluates the type
        // object and sees that name already.
        let matched = match memo {
            Some(Some(key)) => self.type_matches_keyed(spec, &checked, key)?,
            // Resolved in the routine's own scope (ADR-21102): the check
            // runs once the caller's env is back, where a `my class Node`
            // must not re-alias the routine's `--> Node` (#22631).
            Some(None) => {
                self.types.return_scope_pin_depth += 1;
                let matched = self.type_matches_value_checked(spec, &checked);
                self.types.return_scope_pin_depth -= 1;
                matched?
            }
            None => self.type_matches_value_checked(spec, &checked)?,
        };
        if !matched {
            if let Some(held) = self.box_target_returned(spec, &checked) {
                return Ok(held);
            }
            let declared = if spec.contains('[') {
                Some(self.resolve_declared_type_name(spec))
            } else {
                None
            };
            if declared
                .as_deref()
                .is_some_and(|d| d != spec && self.type_matches_value(d, &checked))
            {
                return Ok(value);
            }
            // Inside a role with defaulted parameters the role's own name is
            // bound to its pun class (`Box\0default[Any]`), which is the very
            // type `Box` names (#17206). An object made from the role type
            // object (`Box.bless` in a `--> Box` method) is a `Box` but not
            // an instance of that pun class, so it is checked against the
            // role itself.
            if let std::borrow::Cow::Owned(role) = crate::value::identity::type_identity_name(spec)
                && self.type_matches_value(&role, &checked)
            {
                return Ok(value);
            }
            return Err(self.throw_type_check_return(spec, &checked));
        }
        // A returned container stays one, so the caller can write to it.
        if !value.is_container_ref()
            && let Some(unboxed) = self.native_return(spec, &value)
        {
            return unboxed;
        }
        Ok(value)
    }

    /// Enforce a coercion return type like Str(Numeric:D) or Foo:D().
    fn enforce_coercion_return(&mut self, spec: &str, value: Value) -> Result<Value, RuntimeError> {
        // The coercion reads a plain gather's elements through pure code
        // (ADR-11678).
        // A not-yet-run `.map`/`.grep` Seq (ADR-0058) likewise: the pure
        // coercion would read its still-empty seed, so `--> Hash()` of a
        // `.map` answered `{}` (#17513, Red's `^column-values`).
        if spec.contains('(') {
            self.reify_gather_seq(&value)?;
            self.reify_map_grep_seq(&value)?;
        }
        // Parse the coercion type: strip smiley from the whole spec first
        let (spec_no_smiley, outer_smiley) = super::types::strip_type_smiley(spec);
        let (full_target, source) = if let Some(open) = spec_no_smiley.find('(')
            && spec_no_smiley.ends_with(')')
        {
            let target = &spec_no_smiley[..open];
            let src = &spec_no_smiley[open + 1..spec_no_smiley.len() - 1];
            (target, if src.is_empty() { None } else { Some(src) })
        } else if let Some(open) = spec.find('(')
            && spec.ends_with(')')
        {
            let target = &spec[..open];
            let src = &spec[open + 1..spec.len() - 1];
            (target, if src.is_empty() { None } else { Some(src) })
        } else {
            return Ok(value);
        };

        // Determine definite requirement from target smiley
        let (base_target, target_smiley) = super::types::strip_type_smiley(full_target);
        let requires_definite = target_smiley == Some(":D") || outer_smiley == Some(":D");

        // If there's a source constraint, check it
        if let Some(src) = source {
            // The value must match the source type, OR already be of the target type
            if !self.type_matches_value_checked(src, &value)?
                && !self.type_matches_value_checked(base_target, &value)?
            {
                return Err(self.throw_type_check_return(spec, &value));
            }
        }

        // If value already matches target type, return it directly
        if self.type_matches_value(full_target, &value) {
            return Ok(value);
        }

        // A lazy value (a `gather`/`take` coroutine, a lazy map/grep pipeline)
        // must be reified before an *eager-container* coercion reads its elements:
        // `sub f(--> Array(Seq)) { gather { take 2; take 3 } }` returns `[2, 3]`,
        // not `[]`. Force it into an eager Seq (still `.WHAT` Seq, so an already-
        // passed `(Seq)` source constraint stays satisfied). Only for Array/List
        // targets — a `Seq(...)`/plain `--> Seq` coercion keeps its laziness (the
        // no-paren case returns early above and never reaches here).
        let value = if matches!(base_target, "Array" | "List")
            && let ValueView::LazyList(list) = value.view()
        {
            Value::seq(self.force_lazy_list_bridge(&list)?)
        } else {
            value
        };

        // Try to coerce the value
        let coerced = self.try_coerce_value_for_return(base_target, value.clone())?;
        // A conversion that answers a Failure returns it (`--> E(Int)` given a
        // value the enum has not).
        if super::types::is_failure_value(&coerced) {
            return Ok(coerced);
        }

        // Check if coercion produced a valid result
        if requires_definite && !super::types::value_is_defined(&coerced) {
            return Err(self.throw_coerce_impossible(spec, &value));
        }

        // Check if the coerced value actually matches the target type
        if !self.type_matches_value(base_target, &coerced) {
            return Err(self.throw_coerce_impossible(spec, &value));
        }

        // For subset targets, check the where constraint
        let subset = self.types.registry().subsets.get(base_target).cloned();
        if let Some(subset) = subset
            && let Some(ref pred) = subset.predicate
        {
            let pred_clone = pred.clone();
            if !self.check_where_constraint(&pred_clone, &coerced) {
                return Err(self.throw_coerce_impossible(spec, &value));
            }
        }

        Ok(coerced)
    }

    /// Try to coerce a value for a return type constraint.
    /// For subset types, coerces to the subset's base type first.
    fn try_coerce_value_for_return(
        &mut self,
        target: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // If target is a subset, coerce to the subset's base type
        let subset = self.types.registry().subsets.get(target).cloned();
        if let Some(subset) = subset {
            let (base, _) = super::types::strip_type_smiley(&subset.base);
            return self.try_coerce_value_for_constraint(&format!("{}()", base), value);
        }
        self.try_coerce_value_for_constraint(&format!("{}()", target), value)
    }

    /// Check a where constraint against a value
    fn check_where_constraint(&mut self, pred: &Expr, value: &Value) -> bool {
        // Evaluate the predicate expression to get a callable value
        let pred_val = match self.eval_block_value(&[Stmt::Expr(pred.clone())]) {
            Ok(v) => v,
            Err(_) => return false,
        };
        // Call the predicate with the value
        match self.call_sub_value(pred_val, vec![value.clone()]) {
            Ok(result) => result.truthy(),
            Err(_) => false,
        }
    }
}

pub(super) fn normalize_categorical_operator_name(name: &str) -> String {
    // Keep categorical operator names as-written. Parenthesized operators
    // like infix:<(==)> are distinct from infix:<==>.
    //
    // Only the *quoting* is canonicalised: `infix:«x»` names the same
    // operator as `infix:<x>`, and `<>` is the spelling the parser bakes in
    // for the compile-time form (`&infix:«<»` is `CodeVar("infix:<<>")`), so
    // a name that reaches here as a runtime string has to agree. The
    // `infix:<<x>>` spelling is deliberately left alone — it is ambiguous
    // with a single-angle name whose body is itself bracketed.
    if !name.is_ascii()
        && let Some(colon) = name.find(":\u{ab}")
        && let Some(body) = name[colon + 1 + '\u{ab}'.len_utf8()..].strip_suffix('\u{bb}')
    {
        return format!("{}:<{}>", &name[..colon], body);
    }
    name.to_string()
}

pub(super) fn inferred_operator_arity(name: &str) -> Option<usize> {
    if name.starts_with("infix:<") && name.ends_with('>') {
        return Some(2);
    }
    if (name.starts_with("prefix:<") || name.starts_with("postfix:<")) && name.ends_with('>') {
        return Some(1);
    }
    None
}

fn return_spec_scalar_name(spec: &str) -> Option<String> {
    let s = spec.trim();
    let rest = s.strip_prefix('$')?;
    if rest.is_empty()
        || !rest
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
    {
        return None;
    }
    Some(rest.to_string())
}

fn failure_value_to_error(exception: &Value, origin: Option<&Value>) -> RuntimeError {
    if super::exception_control::is_hand_built_control(exception) {
        return super::exception_control::no_control_handler();
    }
    let message = if let ValueView::Instance { attributes, .. } = exception.view() {
        attributes
            .as_map()
            .get(crate::sym!("message"))
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| "Died".to_string())
    } else {
        "Died".to_string()
    };
    let mut err = RuntimeError::new(message);
    // The Failure stores its origin separately from the unthrown exception.
    if let Some(orig) = attach_failure_origin_on_throw(exception, origin) {
        err.set_failure_original_backtrace(Some(orig));
    }
    err.exception = Some(Box::new(exception.clone()));
    err
}

/// Keep a Failure's origin off its exception until the Failure is thrown.
/// At the throw, expose the original frames through `.backtrace`.
pub(crate) fn attach_failure_origin_on_throw(
    exception: &Value,
    origin: Option<&Value>,
) -> Option<String> {
    let Some(origin) = origin else {
        return crate::runtime::Interpreter::exception_backtrace_text(exception);
    };
    let text = if let ValueView::Instance { attributes, .. } = origin.view() {
        attributes
            .as_map()
            .get(crate::sym!("text"))
            .map(Value::to_string_value)
            .unwrap_or_default()
    } else {
        origin.to_string_value()
    };
    if let ValueView::Instance { attributes, .. } = exception.view() {
        attributes.insert_if_absent(
            "backtrace".to_string(),
            if matches!(origin.view(), ValueView::Instance { .. }) {
                origin.clone()
            } else {
                crate::runtime::Interpreter::backtrace_value_from_string_with_runtime(&text, true)
            },
        );
    }
    Some(text)
}

/// Get the display type name for error messages (Package shows its name)
fn display_type_name(value: &Value) -> String {
    match value.view() {
        ValueView::Package(name) => name.resolve(),
        _ => super::utils::value_type_name(value).to_string(),
    }
}

/// Get a gist-like representation for error messages
fn display_gist(value: &Value) -> String {
    match value.view() {
        ValueView::Package(name) => name.resolve(),
        ValueView::Str(s) => format!("\"{}\"", *s),
        ValueView::Int(i) => i.to_string(),
        ValueView::BigInt(n) => n.to_string(),
        ValueView::Num(_) | ValueView::Rat(..) => crate::value::raku_repr::raku_value(value),
        ValueView::Bool(b) => if b { "True" } else { "False" }.to_string(),
        ValueView::Nil => "Nil".to_string(),
        _ => value.to_string_value(),
    }
}

impl crate::runtime::type_state::TypeState {
    /// The one declared enum that has a variant named `key`, as `(enum name,
    /// index)`. `None` when no enum or more than one has it: the bare spelling
    /// of a module's enum value (`--> Comma`) is only unambiguous then.
    // Cost: O(e * v), e = declared enums, v = variants per enum.
    fn sole_enum_with_variant(&self, key: &str) -> Option<(String, usize)> {
        let mut found: Option<(String, usize)> = None;
        for (name, variants) in &self.registry().enum_types {
            if let Some(index) = variants.iter().position(|(k, _)| k == key) {
                if found.is_some() {
                    return None;
                }
                found = Some((name.clone(), index));
            }
        }
        found
    }

    /// The registered name of the enum written `name`: that exact key, else the
    /// one declared enum whose package-qualified name ends in `::name`.
    // Cost: O(e), e = declared enums.
    fn enum_registry_name(&self, name: &str) -> Option<String> {
        let enums = &self.registry().enum_types;
        if enums.contains_key(name) {
            return Some(name.to_string());
        }
        let suffix = format!("::{name}");
        // A `my enum` has its site in its key (`M::E\0<id>`).
        let mut hits = enums.keys().filter(|k| {
            let source = k.split_once('\u{0}').map_or(k.as_str(), |(source, _)| source);
            source.ends_with(&suffix) || (source == name && source.len() < k.len())
        });
        let first = hits.next()?;
        hits.next().is_none().then(|| first.clone())
    }
}
