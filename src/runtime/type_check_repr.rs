//! The `(repr)` tail of a type-check message, for a value whose repr needs the
//! interpreter.
//!
//! Rakudo words a failed assignment as `expected R but got F (F.new)`: the
//! offending value's type name, then its `.raku` in parentheses. For a number,
//! a string, a type object or a plain collection (`List`, `Array`, `Hash`,
//! `Pair`, `Range`, `Set`, ...) that text is a pure function of the value
//! (`runtime::utils::value_short_repr`, which renders through `raku_value`).
//! For an *object* it is a method call -- a class may declare its own `raku`,
//! and the default renders the public attributes -- so it cannot be built by
//! the interpreter-free error constructors. This is the interpreter-aware half:
//! it asks the object, then hands the finished text to the pure builder.
//!
//! The user's `raku` runs through compiled method dispatch
//! (`try_dispatch_compiled_method_direct`), and the built-in default through
//! `default_instance_repr`, the same renderer `.raku` itself reaches -- neither
//! is a tree-walk fallback. A container *holding* an object (`[Foo.new]`) is
//! rendered by `raku_element_repr`, the leaf dispatch `.raku` on that container
//! already uses, so the message agrees with `.raku` by construction.

use super::*;
use crate::builtins::methods_0arg::raku_repr::{needs_raku_dispatch, raku_value};
use crate::runtime::container_needs_raku_dispatch;

/// How the message of a `:D` target handed its own type object goes on.
const PERHAPS_NIL: &str = " (perhaps Nil was assigned";

/// The interned `raku` method name.
fn raku_sym() -> crate::symbol::Symbol {
    static SYM: std::sync::OnceLock<crate::symbol::Symbol> = std::sync::OnceLock::new();
    *SYM.get_or_init(|| crate::sym!("raku"))
}

impl Interpreter {
    /// The `(repr)` suffix naming `val` in a type-check message, or `""` when it
    /// has none. A value the pure renderer can spell (numbers, strings, `Pair`s,
    /// `Range`s, `List`s, `Array`s, `Hash`es, `Set`s, ...) is answered by
    /// `value_short_repr`; an `Instance` is asked for its `.raku`, and a `Sub` or
    /// a container holding an object goes through the same leaf dispatch `.raku`
    /// itself uses (`raku_element_repr`).
    // Cost: O(t) plus the cost of the dispatched `.raku` calls (and of running an
    // unrun `.map`/`.grep` callback or gather), t = length of the value's `.raku` text; the text kept is cut to a constant length by
    // `short_repr_of_raku`. Rakudo renders the whole `.raku` too.
    pub(crate) fn type_check_got_repr(&mut self, val: &Value) -> String {
        // A raw VM collection has no `.raku`: Rakudo shows its `BOOT*` type.
        if val.is_vm_collection()
            && let Some(name) = val.vm_boot_type_name()
        {
            return format!("({name})");
        }
        let val = &utils::decont_for_repr(val);
        // A not-yet-run `.map`/`.grep` Seq reads as its empty seed until it is
        // pulled (ADR-0058); `.raku` reifies it, so the message does too. A
        // callback that dies leaves the seed, which is still a valid repr.
        let _ = self.reify_map_grep_seq(val);
        let _ = self.reify_gather_seq(val);
        let _ = self.reify_for_pure_text(val);
        if let ValueView::LazyList(ll) = val.view()
            && Self::lazy_seq_raku_applies(&ll)
            && let Ok(text) = self.lazy_seq_raku(&ll)
        {
            return utils::short_repr_of_raku(&text);
        }
        // Another thread may be writing to the array that is shown.
        let copy = crate::value::container_tree::rendered_copy(val, false);
        let val = copy.as_ref().unwrap_or(val);
        // `Array[Str].new("a")`: the element type is the interpreter's to tell.
        if let Some(Ok(text)) = self.typed_container_raku(val) {
            return utils::short_repr_of_raku(&text.to_string_value());
        }
        if !needs_raku_dispatch(val) && !container_needs_raku_dispatch(val) {
            return utils::value_short_repr(val);
        }
        if !matches!(val.view(), ValueView::Instance { .. }) {
            // A `Sub`, or a container holding an object: the pure container
            // rules with each dispatch-needing leaf rendered by its own `.raku`.
            // One that dies leaves the pure text: the message must name the
            // type mismatch, not that.
            return match self.raku_element_repr(val) {
                Ok(text) => utils::short_repr_of_raku(&text),
                Err(_) => utils::value_short_repr(val),
            };
        }
        // A `raku` the program declared wins; only a class without one gets the
        // built-in attribute dump. A user method that dies still yields the
        // default text: the message must name the type mismatch, not that.
        let user = match self.try_dispatch_compiled_method_direct(val, "raku", &[]) {
            Some(Ok(text)) => Some(text),
            _ => None,
        };
        // A built-in object type keeps its `.raku` in a native method handler,
        // not in the user-class attribute dump below (#10677): the pure table
        // for a `Blob`/`Buf`, the native instance handlers for an `IO::Path`.
        let text = user
            .or_else(
                || match crate::builtins::native_method_0arg(val, raku_sym()) {
                    Some(Ok(text)) => Some(text),
                    _ => None,
                },
            )
            .or_else(|| self.native_instance_raku(val))
            .or_else(|| match self.default_instance_repr(val, "raku", &[]) {
                Some(Ok(text)) => Some(text),
                _ => None,
            })
            .map(|text| text.to_string_value())
            .unwrap_or_else(|| raku_value(val));
        utils::short_repr_of_raku(&text)
    }

    /// `.raku` from the native instance handlers of a built-in class
    /// (`IO::Path`, ...), when the class has one.
    fn native_instance_raku(&mut self, val: &Value) -> Option<Value> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = val.view()
        else {
            return None;
        };
        let class_name = class_name.resolve();
        if !self.is_native_method(&class_name, "raku") {
            return None;
        }
        self.call_native_instance_method(&class_name, &attributes.as_map(), "raku", Vec::new())
            .ok()
    }

    /// The `X::TypeCheck::Assignment` for storing `val` into `var_name`
    /// (constraint `expected`), its message carrying the object's real `.raku`.
    pub(crate) fn type_check_assignment_failure(
        &mut self,
        var_name: &str,
        expected: &str,
        val: &Value,
    ) -> RuntimeError {
        let val = &utils::decont_for_repr(val);
        let value_type = self.declared_value_constraint(expected);
        let expected = match &value_type {
            Some((wanted, nominal)) if self.type_matches_value(nominal, val) => {
                return utils::type_check_assignment_value_error(var_name, wanted, val);
            }
            Some((_, nominal)) => nominal.as_str(),
            None => expected,
        };
        let kind = self.expected_container_kind(expected);
        let hint = self.container_binding_hint(expected, kind, val);
        // As for a binding, a value an Associative expectation refuses is
        // named by its type alone.
        let repr = if kind.associative {
            String::new()
        } else {
            self.type_check_got_repr(val)
        };
        let err = utils::type_check_assignment_error_with_hint(var_name, expected, val, &repr, hint);
        self.with_complaint(err)
    }

    /// The `X::Comp::TypeCheck` for declaring the constant `name` (constraint
    /// `expected`) as `val`.
    pub(crate) fn type_check_constant_failure(
        &mut self,
        name: &str,
        expected: &str,
        val: &Value,
    ) -> RuntimeError {
        let repr = self.type_check_got_repr(val);
        utils::type_check_constant_error_with_repr(name, expected, val, &repr)
    }

    /// The `X::TypeCheck::Binding` for `:=` binding `val` to a variable typed
    /// `expected`, its message carrying the object's real `.raku`.
    pub(crate) fn type_check_binding_failure(
        &mut self,
        expected: &str,
        val: &Value,
    ) -> RuntimeError {
        // A variable's container is named by the value in it.
        let val = &utils::decont_for_repr(&val.unwrap_varref().deref_container());
        let repr = self.type_check_got_repr(val);
        let err = utils::type_check_binding_typed_error(expected, val, &repr);
        self.with_complaint(err)
    }

    /// The `X::TypeCheck::Binding::Parameter` for binding `value` to the routine
    /// parameter `param` (constraint `expected`), its message carrying the
    /// object's real `.raku`.
    pub(crate) fn typecheck_binding_parameter_failure(
        &mut self,
        param: &str,
        expected: &str,
        value: &Value,
    ) -> RuntimeError {
        // A constant or an enum value as the type: its own type is the
        // nominal one, and the value a constraint on top of it.
        let spelled = crate::type_smiley::strip_type_smiley(expected);
        if !crate::runtime::utils::is_known_type_constraint(spelled)
            && !self.has_type_direct(spelled)
            && let Some(wanted) = self.constraint_value(spelled)
        {
            let nominal = crate::value::types::what_type_name(&wanted);
            let held = value.deref_container();
            if self.type_matches_value(&nominal, &held) {
                return crate::runtime::utils::typecheck_binding_parameter_value(
                    param, &wanted, &held,
                );
            }
            let nominal = crate::value::user_facing_type_name(&nominal).into_owned();
            return self.typecheck_binding_parameter_failure(param, &nominal, value);
        }
        if let Some(error) = crate::runtime::box_native::native_param_refusal(spelled, value) {
            return error;
        }
        // Rakudo iterates what an `@` parameter is given, and a Failure throws.
        if expected == "Positional"
            && let Some(error) = self.failure_to_runtime_error_if_unhandled(value.descalarize())
        {
            return error;
        }
        let expected_is = self.expected_container_kind(expected);
        // Rakudo's `X::TypeCheck.gotn` names the argument by its type alone
        // when the expected type is Associative.
        let repr = if expected_is.associative {
            String::new()
        } else {
            self.type_check_got_repr(value)
        };
        let hint = self.container_binding_hint(expected, expected_is, value);
        let err = crate::runtime::utils::typecheck_binding_parameter_with_hint(
            param, expected, value, &repr, hint,
        );
        self.with_complaint(err)
    }

    /// The message of a `:=` bind of `value` to a container variable whose
    /// expected type is `expected` (`Positional`, `Associative[Int]`, ...):
    /// `Type check failed in binding; expected E but got T (repr)`, plus
    /// rakudo's beginner hint, word-wrapped as `X::TypeCheck::Binding.message`
    /// does. An Associative expectation names the argument by its type alone.
    // Cost: O(1) type-object checks plus one `.raku` of `value`.
    pub(crate) fn container_binding_message(&mut self, expected: &str, value: &Value) -> String {
        let kind = self.expected_container_kind(expected);
        let got_type = crate::runtime::utils::got_type_name(value);
        let repr = if kind.associative {
            String::new()
        } else {
            self.type_check_got_repr(value)
        };
        let mut explain = format!("expected {expected} but got {got_type}");
        if !repr.is_empty() {
            explain.push(' ');
            explain.push_str(&repr);
        }
        if let Some(hint) = self.container_binding_hint(expected, kind, value) {
            explain.push_str(". ");
            explain.push_str(hint);
        }
        format!(
            "Type check failed in binding; {}",
            crate::word_wrap::naive_word_wrap(&explain, 72)
        )
    }

    /// Bind `value` to a native routine's `&`-sigiled parameter `param`
    /// (`&code` of `Promise.start`/`.then`, `&producer` of `Supply.on-demand`):
    /// anything that is not Callable is `X::TypeCheck::Binding::Parameter`, as
    /// rakudo's signature binder reports it (an empty `{ }` is a Hash, #12801).
    // Cost: O(1) for a built-in Callable; one type check (an MRO walk) for an
    // object.
    pub(crate) fn bind_callable_param(
        &mut self,
        param: &str,
        value: &Value,
    ) -> Result<(), RuntimeError> {
        if self.type_matches_value("Callable", value) {
            return Ok(());
        }
        Err(self.typecheck_binding_parameter_failure(param, "Callable", value))
    }

    /// `err`, a failed type check, its message explaining the mismatch as
    /// rakudo's `X::TypeCheck.explain` does: a typed container is named with
    /// its element type, an Associative expectation names the value by its type
    /// alone, a container expectation given an untyped container gets the
    /// beginner hint, and the whole is word-wrapped.
    // Cost: O(m) plus O(1) type-object checks, m = message length.
    pub(super) fn explained(&mut self, mut err: RuntimeError) -> RuntimeError {
        let Some(ValueView::Instance { attributes, .. }) =
            err.exception.as_deref().map(Value::view)
        else {
            return err;
        };
        let Some(got) = attributes.as_map().get("got").cloned() else {
            return err;
        };
        let Some((head, explain)) = err.message.split_once("; expected ") else {
            return err;
        };
        let plain_name = utils::got_type_name(&got);
        // A message built without the interpreter names a container by its
        // class alone (`Hash`, not `Hash[Int]`).
        let class_name = crate::runtime::value_type_name(&got);
        let Some((expected, tail)) = [plain_name.as_str(), class_name]
            .iter()
            .find_map(|name| explain.split_once(&format!(" but got {name}")))
        else {
            return err;
        };
        // A parameter's failure carries its hint, and is wrapped, already.
        if tail.contains('\n') {
            return err;
        }
        let (repr, perhaps) = match tail.find(PERHAPS_NIL) {
            Some(at) => tail.split_at(at),
            None => (tail, ""),
        };
        let held = utils::decont_for_repr(&got);
        let name = match held.view() {
            ValueView::Array(..) | ValueView::Hash(_)
                if self.types.has_container_type_metadata(&held) =>
            {
                self.dispatch_caret_name(&held)
                    .map_or(plain_name, |name| name.to_string_value())
            }
            _ => self.composed_type_name(&held).unwrap_or(plain_name),
        };
        let kind = self.expected_container_kind(expected);
        let mut text = format!("expected {expected} but got {name}");
        if !kind.associative {
            text.push_str(repr);
        }
        if let Some(hint) = self.container_binding_hint(expected, kind, &got) {
            text.push_str(". ");
            text.push_str(hint);
        }
        let message = format!(
            "{head}; {}{perhaps}",
            crate::word_wrap::naive_word_wrap(&text, 72)
        );
        attributes.insert("message", Value::str(message.clone()));
        err.message = message.into();
        err
    }

    /// Whether the expected type (a type name as a type-check message spells
    /// it: `Positional[Int]`, `Hash`, `Array:D`, ...) is Positional and/or
    /// Associative, i.e. `$!expected ~~ Positional` in rakudo's terms.
    // Cost: O(1) type-object checks (plus the MRO walk of a user class).
    fn expected_container_kind(&mut self, expected: &str) -> ExpectedContainerKind {
        let (base, _) = crate::runtime::types::strip_type_smiley(expected);
        let ty = Value::package(crate::symbol::Symbol::intern(base));
        ExpectedContainerKind {
            positional: self.type_matches_value("Positional", &ty),
            associative: self.type_matches_value("Associative", &ty),
        }
    }

    /// Rakudo's beginner hint for a container binding failure
    /// (`X::TypeCheck.explain`): a Positional expectation of Arrays suggests an
    /// array of Arrays was meant; otherwise a Positional or Associative
    /// expectation given an argument whose `.of` is `Mu` (an untyped `Array`,
    /// `List`, `Hash`, `Map`, `Pair`, `Range`, or such a type object) is told
    /// to pass an explicitly typed container.
    // Cost: O(1) type-object checks.
    fn container_binding_hint(
        &mut self,
        expected: &str,
        kind: ExpectedContainerKind,
        value: &Value,
    ) -> Option<&'static str> {
        const ARRAY_HINT: &str = "You have to pass an explicitly typed array, not one that just might happen to contain elements of the correct type.";
        const HASH_HINT: &str = "You have to pass an explicitly typed hash, not one that just might happen to contain elements of the correct type.";
        let mut hint = None;
        if kind.positional {
            if self.expected_of_is_array(expected) {
                hint = Some("Did you mean to expect an array of Arrays?");
            } else if self.types.got_of_is_mu(value) {
                hint = Some(ARRAY_HINT);
            }
        }
        // Rakudo tests Associative after Positional and lets it win, exactly
        // as here (no built-in type is both).
        if kind.associative && self.types.got_of_is_mu(value) {
            hint = Some(HASH_HINT);
        }
        hint
    }

    /// `$!expected.of ~~ Array` for a parameterized expectation
    /// (`Positional[Array]`, `Array[Array[Int]]`).
    fn expected_of_is_array(&mut self, expected: &str) -> bool {
        let (base, _) = crate::runtime::types::strip_type_smiley(expected);
        let Some(open) = base.find('[') else {
            return false;
        };
        let Some(of) = base[open + 1..].strip_suffix(']') else {
            return false;
        };
        let (of, _) = crate::runtime::types::strip_type_smiley(of);
        let of_ty = Value::package(crate::symbol::Symbol::intern(of));
        self.type_matches_value("Array", &of_ty)
    }


    /// The `X::TypeCheck::Assignment` for storing `val` as an element of the typed
    /// container `var_name` (`Type check failed for an element of @a; ...`), its
    /// message carrying the object's real `.raku`.
    pub(crate) fn type_check_element_failure(
        &mut self,
        var_name: &str,
        expected: &str,
        val: &Value,
    ) -> RuntimeError {
        if !utils::format_var_name_for_error(var_name).starts_with('%')
            && let Some(refusal) = self.native_element_refusal(expected, val, None)
        {
            return refusal;
        }
        let repr = self.type_check_got_repr(val);
        // A container a `$` variable holds was made without a name of its own.
        let err = if var_name.starts_with("element of ") {
            RuntimeError::typecheck_assignment_with_repr(expected, val, Some(var_name), &repr)
        } else if utils::format_var_name_for_error(var_name).starts_with('$') {
            RuntimeError::typecheck_assignment_with_repr(expected, val, None, &repr)
        } else {
            utils::type_check_element_typed_error_with_repr(var_name, expected, val, &repr)
        };
        self.with_complaint(err)
    }

    /// [`Self::type_check_assignment_failure`] for the store paths that name the
    /// target optionally (`symbol`, e.g. `$!r`) and carry no variable name at all
    /// when stored through an alias: `RuntimeError::typecheck_assignment_with_repr`
    /// with the object's real `.raku` in its message.
    pub(crate) fn typecheck_assignment_failure(
        &mut self,
        expected: &str,
        val: &Value,
        symbol: Option<&str>,
    ) -> RuntimeError {
        let value_type = self.declared_value_constraint(expected);
        let expected = match &value_type {
            Some((wanted, nominal)) if self.type_matches_value(nominal, val) => {
                return utils::type_check_assignment_value_error(
                    symbol.unwrap_or_default(),
                    wanted,
                    val,
                );
            }
            Some((_, nominal)) => nominal.as_str(),
            None => expected,
        };
        let repr = self.type_check_got_repr(val);
        let err = RuntimeError::typecheck_assignment_with_repr(expected, val, symbol, &repr);
        self.with_complaint(err)
    }
}

/// Which container roles an expected type does (see
/// `Interpreter::expected_container_kind`).
#[derive(Clone, Copy)]
struct ExpectedContainerKind {
    positional: bool,
    associative: bool,
}

impl crate::runtime::type_state::TypeState {
    /// `$!got.^can('of') && $!got.of =:= Mu`: an untyped `Array`/`List`/
    /// `Hash`/`Map`, a `Pair` or a `Range` (or the bare type object of one).
    /// A typed container, a QuantHash, a `Buf`, a `Seq` or a non-container
    /// answers false.
    fn got_of_is_mu(&self, value: &Value) -> bool {
        let value = utils::decont_for_repr(value);
        match value.view() {
            ValueView::Package(name) => matches!(
                name.as_str(),
                "Array" | "List" | "Hash" | "Map" | "Pair" | "Range"
            ) || self.is_untyped_container_class(name.as_str()),
            ValueView::Instance { class_name, .. } => {
                self.is_untyped_container_class(class_name.as_str())
            }
            ValueView::Array(..) | ValueView::Hash(_) => self
                .container_type_metadata(&value)
                .is_none_or(|info| info.value_type == "Mu"),
            ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => true,
            _ => false,
        }
    }

    /// Whether `name` is a user class that inherits from `Array` or `Hash`
    /// without an element type.
    // Cost: O(m), m = classes in the MRO, plus `typed_container_parent`.
    fn is_untyped_container_class(&self, name: &str) -> bool {
        ["Array", "Hash"].iter().any(|base| {
            self.class_mro(name).iter().any(|class| class.as_str() == *base)
                && self.typed_container_parent(name, base).is_none()
        })
    }
}
