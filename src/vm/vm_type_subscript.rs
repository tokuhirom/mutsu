//! `T[...]` and `$x[...]` when the target is a type object (#19881, #23159).
//!
//! A subscript on a type NAME (`Array[Int]`, `R[$list]`) parameterizes the
//! type. On any other expression whose value happens to be a type object (an
//! unassigned `$x`, a missing element) it reads an element of a one-item
//! list, as rakudo's `Any.AT-POS` does. Only the compiler sees which of the
//! two was written, so it puts [`OpCode::TypeNameSubscript`] between a
//! bareword target and the subscript op; a plain subscript op never
//! parameterizes.
use super::*;
use crate::opcode::subscript_target_sites::SubscriptTarget;

/// How a value subscript treats its type object (rakudo's `Any.AT-POS`).
#[derive(Clone, Copy, PartialEq)]
enum TypeObjectSource {
    /// A `Scalar` container holds it: every element is still missing.
    Container,
    /// The bare value, a list of one item.
    Value,
}

/// Whether `value` is a type object of any of the forms a parameterization
/// answers with (`Array[Int]`, `R[Int]`, what a `^parameterize` built).
// Cost: O(d), d = nested mixins.
pub(super) fn is_type_object_form(value: &Value) -> bool {
    match value.view() {
        ValueView::Package(_) | ValueView::ParametricRole { .. } | ValueView::CustomType(_) => true,
        ValueView::Mixin(inner, _) => is_type_object_form(inner),
        _ => false,
    }
}

/// `$t[0;1]` where `$t` holds the type object `name`: `AT-POS` has no
/// candidate for `dims` indices.
// Cost: O(d), d = dims, plus the message.
pub(super) fn multi_dim_type_object_error(name: Symbol, dims: usize) -> RuntimeError {
    let indices = vec!["BOOTInt"; dims].join(", ");
    RuntimeError::typed_msg(
        "X::Multi::NoMatch",
        format!(
            "Cannot resolve caller AT-POS({name}:U: {indices}); none of these signatures matches"
        ),
    )
}

/// Whether no item of the container `list` is in a `Scalar`: what a List, a
/// Map or a Capture was made from, and the values a slurpy parameter took.
// Cost: O(k), k = items.
fn holds_bare_items(list: &Value) -> bool {
    let is_cell = |item: &Value| item.is_container_ref();
    match list.view() {
        ValueView::Array(items, kind) if kind.is_immutable_list() => !items.iter().any(is_cell),
        ValueView::Array(items, _) => {
            items.iter().next().is_some() && items.iter().all(Value::is_immutable_element)
        }
        ValueView::Hash(items) => {
            (items.bare_values || items.declared_type.as_deref() == Some("Map"))
                && !items.values().any(is_cell)
        }
        ValueView::Capture { positional, named } => {
            !positional.iter().chain(named.values()).any(is_cell)
        }
        _ => false,
    }
}

impl Interpreter {
    /// Stack: `[target, index] -> [target, index]`, or `[(type,), 0]` when
    /// `target` is a type object: the subscript op that follows, whichever
    /// spelling it is, then reads the parameterized type.
    ///
    /// `grouped` says the bracket holds ONE item, a parenthesized list or a
    /// scalar variable: `R[(1, 2)]` and `R[$list]` pass one `List` to a role
    /// where `R[1, 2]` passes two values, as a call's arguments do. A Slip
    /// still spreads, as `R[|@a]` does.
    // Cost: O(1) unless the target is a type object, then as the
    // parameterization.
    pub(super) fn exec_type_name_subscript_op(
        &mut self,
        code: &CompiledCode,
        grouped: bool,
        name_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let [.., target, _] = self.stack.as_slice() else {
            return Ok(());
        };
        let target = target.clone().into_deref();
        let ValueView::Package(name) = target.view() else {
            return Ok(());
        };
        if name_idx.is_some_and(|idx| self.bare_word_is_call(code, idx, name)) {
            return Ok(());
        }
        if name == crate::symbol::wk::any() {
            return Err(crate::runtime::runtime_class_query::not_parametric_error(
                name,
            ));
        }
        let index = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.pop();
        let index = if grouped
            && self.types.is_role(name.as_str())
            && !matches!(index.view(), ValueView::Slip(_))
        {
            Value::array(vec![index])
        } else {
            index
        };
        self.stack.push(target);
        self.stack.push(index);
        self.dispatch.type_name_subscript = true;
        let result = self.exec_index_op_with_positional(true);
        self.dispatch.type_name_subscript = false;
        result?;
        let ty = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.push(Value::array(vec![ty]));
        self.stack.push(Value::int(0));
        Ok(())
    }

    /// Whether the bareword of constant `name_idx`, which answered the type
    /// `ty`, was the call of a sub (`sub f { Int }; f[0]`) and not a type's
    /// name or a constant that holds one.
    // Cost: O(1) when the word is the type's own name, else a few probes.
    fn bare_word_is_call(&mut self, code: &CompiledCode, name_idx: u32, ty: Symbol) -> bool {
        let word = code.const_sym(name_idx);
        let bare = crate::type_smiley::strip_type_smiley(word.as_str());
        // The env probe first: an imported type (`CArray`) is bound there by
        // its short name, and `has_type` walks the term stores before it.
        if ty == word || self.env().contains_key(bare) {
            return false;
        }
        // The routine tables before `has_type`: their answers are cached per
        // name, and hardly any type's name is a sub's too, so a module's own
        // `CArray[Str].new` stops here.
        let bare_sym = if bare.len() == word.as_str().len() {
            word
        } else {
            Symbol::intern(bare)
        };
        (self
            .env()
            .contains_key_sym(crate::symbol::amp_sym(bare_sym))
            || self.has_declared_function_cached_sym(bare, bare_sym)
            || self.has_multi_function_cached_sym(bare, bare_sym))
            && !self.has_type(bare)
    }

    /// The operands of the positional subscript op at `ip` are on the stack:
    /// note whether the target is a type object that no container holds, by
    /// what the compiler recorded about the target
    /// (`opcode/subscript_target_sites.rs`).
    // Cost: O(1); a tag read when the target is no type object, else
    // O(log s + k), s = recorded sites in the chunk, k = items of the List an
    // element was read from.
    pub(super) fn note_bare_type_object_target(&mut self, code: &CompiledCode, ip: usize) {
        let [.., target, _] = self.stack.as_slice() else {
            return;
        };
        if target.package_symbol().is_none() {
            return;
        }
        self.dispatch.bare_type_object_target = match code.subscript_target_at(ip) {
            None => false,
            Some(SubscriptTarget::Value) => true,
            Some(SubscriptTarget::ReadBy(at)) => self.op_reads_bare_value(code, at),
        };
    }

    /// Whether what the op at `at` read is a value no container holds.
    // Cost: O(k), k = items of the List an element was read from, else O(1).
    fn op_reads_bare_value(&self, code: &CompiledCode, at: usize) -> bool {
        match code.ops.get(at) {
            Some(OpCode::GetBareWord(..) | OpCode::LoadConst(_)) => true,
            // The topic of a `map` block, which reads it by name.
            Some(OpCode::GetGlobal(name_idx, _)) => {
                self.env_topic_is_readonly_value(u32::MAX, code.const_sym(*name_idx))
            }
            Some(OpCode::GetLocal(slot) | OpCode::GetLocalDeferred(slot)) => {
                if self.given_topic_slot_holds_value(code, *slot)
                    || self.for_topic_slot_is_readonly_value(code, *slot)
                {
                    return true;
                }
                let holds_container = self
                    .locals
                    .get(*slot as usize)
                    .is_some_and(Value::is_container_ref);
                code.locals.get(*slot as usize).is_some_and(|name| {
                    // A sigilless term, whose slot holds any container itself.
                    (name.starts_with('\\') && !holds_container)
                        || matches!(name.as_str(), "self" | "?CLASS" | "?ROLE")
                        || self.name_is_readonly_binding_for(name, None)
                })
            }
            // An item of a List, a Map, a Capture or slurped arguments in a
            // variable, unless it is a variable's container (`($x, 1)`).
            Some(OpCode::Index { .. } | OpCode::IndexInvocantRef { .. }) => {
                let list = match at.checked_sub(2).and_then(|at| code.ops.get(at)) {
                    Some(OpCode::GetLocal(slot) | OpCode::GetLocalDeferred(slot)) => {
                        self.locals.get(*slot as usize).map(Value::deref_container)
                    }
                    Some(OpCode::GetArrayVar(name)) => self
                        .env()
                        .get_sym(code.const_sym(*name))
                        .map(Value::deref_container),
                    _ => None,
                };
                list.is_some_and(|list| holds_bare_items(&list))
            }
            _ => false,
        }
    }

    /// `target[index]` for a type object `target` that is not a type name.
    // Cost: O(k), k = indices, plus one call for a WhateverCode index.
    pub(super) fn index_type_object(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<Value, RuntimeError> {
        let source = if std::mem::take(&mut self.dispatch.bare_type_object_target) {
            TypeObjectSource::Value
        } else {
            TypeObjectSource::Container
        };
        if matches!(target.view(), ValueView::Package(name) if name == crate::sym!("Mu")) {
            return Err(crate::vm::vm_typed_scalar_vivify::mu_subscript_refusal(
                true,
                Some(index),
            ));
        }
        if let ValueView::Package(name) = target.view()
            && name == crate::sym!("Junction")
        {
            return Err(RuntimeError::typed(
                "X::Multi::NoMatch",
                [(
                    "message".to_string(),
                    Value::str(format!(
                        "Cannot resolve caller postcircumfix:<[ ]>(({name}), {}); none of these signatures matches",
                        index.to_string_value()
                    )),
                )]
                .into_iter()
                .collect(),
            ));
        }
        self.type_object_element(target, index, source)
    }

    /// `array[Str]`: the elements of an `array` are of a native type. A type
    /// that the program declares is let through, for it may be a native one.
    // Cost: O(l), l = length of the argument's name.
    pub(crate) fn refuse_boxed_array_element(
        &self,
        name: &str,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        if name == "array"
            && let [arg] = args
            && let ValueView::Package(element) = arg.view()
            && element
                .as_str()
                .starts_with(|c: char| c.is_ascii_uppercase())
            && !self.types.user_declared_classes.contains(element.as_str())
            && !self.types.is_role(element.as_str())
        {
            return Err(RuntimeError::new(format!(
                "Can only parameterize array with a native type, not {element}"
            )));
        }
        Ok(())
    }

    /// The type arguments `name[args]` keeps, for a built-in container type or
    /// a user class that inherits from one: `Array` and the quant hashes take
    /// one, `Hash` up to three. A value is no type for an
    /// `Array` or a `Hash`; a quant hash takes its type. Any other type's
    /// arguments come back as they are.
    // Cost: O(m + a), m = classes in the MRO of `name`, a = arguments.
    pub(super) fn accepted_container_type_args(
        &self,
        name: &str,
        mut args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.refuse_boxed_array_element(name, &args)?;
        const QUANT_HASHES: [&str; 6] = ["Set", "SetHash", "Bag", "BagHash", "Mix", "MixHash"];
        let base = |name: &str| {
            ["Array", "Hash"]
                .into_iter()
                .chain(QUANT_HASHES)
                .find(|base| *base == name)
        };
        let Some(base) = base(name).or_else(|| {
            let user = self.types.has_class(name) && !name.contains('[');
            user.then(|| self.types.class_mro(name))?
                .iter()
                .find_map(|class| base(class.as_str()))
        }) else {
            return Ok(args);
        };
        let is_value = |arg: &Value| {
            matches!(
                arg.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(..)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
            )
        };
        if base == "Hash" {
            args = crate::runtime::hash_type_arguments::canonical_hash_arguments(args)?;
        } else if args.len() > 1 {
            return Err(RuntimeError::new(format!(
                "Too many positionals passed; expected 3 arguments but got {}",
                args.len() + 2
            )));
        }
        for arg in args.iter_mut().filter(|arg| is_value(arg)) {
            if matches!(base, "Array" | "Hash") {
                return Err(RuntimeError::new(format!(
                    "Can not parameterize {name} with {}",
                    crate::builtins::methods_0arg::raku_repr::raku_value(arg)
                )));
            }
            *arg = Value::package(Symbol::intern(&crate::value::types::what_type_name(arg)));
        }
        Ok(args)
    }

    /// The missing element of a container that holds the type object `ty`:
    /// `Any`, or what a typed array starts its elements as.
    // Cost: O(n + c), n = length of the type's name, c = its parent classes.
    fn missing_element_of_type(&self, ty: &Value) -> Value {
        self.missing_item_of_type(ty, "Array")
    }

    /// The value of a key a container that holds the type object `ty` lacks:
    /// `Any`, or what a typed hash starts its values as.
    // Cost: as `missing_element_of_type`.
    pub(super) fn missing_value_of_type(&self, ty: &Value) -> Value {
        self.missing_item_of_type(ty, "Hash")
    }

    /// The type argument of the container type `base` that `ty` is or inherits
    /// from, as written (`Hash[Int:D]<a>` is `Int:D`), else `Any`.
    // Cost: O(n + c), n = length of the type's name, c = its parent classes.
    fn missing_item_of_type(&self, ty: &Value, base: &str) -> Value {
        let Some(item) = ty
            .package_symbol()
            .and_then(|name| self.type_arguments_of(name.as_str(), base))
            .and_then(|args| {
                crate::runtime::split_balanced_comma_list(&args)
                    .first()
                    .map(|item| item.trim().to_string())
            })
        else {
            return Value::package(crate::symbol::wk::any());
        };
        let bare = crate::type_smiley::strip_type_smiley(&item);
        if bare.len() < item.len() {
            return Value::package(Symbol::intern(&item));
        }
        self.nominal_element_type_object(&item)
    }

    // Cost: O(k), k = indices, plus one call for a WhateverCode index.
    fn type_object_element(
        &mut self,
        target: &Value,
        index: &Value,
        source: TypeObjectSource,
    ) -> Result<Value, RuntimeError> {
        // `*` is the number of elements, which a type object has none of; the
        // array a container gets has one place.
        let elems = i64::from(source == TypeObjectSource::Container);
        if let Some(position) = self.eval_whatever_code_index(index, elems) {
            return self.type_object_element(target, &position, source);
        }
        if let Some(list) = crate::vm::vm_var_assign_index_named::finite_int_range_as_list(index) {
            return self.type_object_element(target, &list, source);
        }
        let position = match index.view() {
            ValueView::Int(i) => i,
            ValueView::Whatever => return Ok(Value::array(vec![target.clone()])),
            ValueView::Package(_) => {
                return Err(self.type_object_index_error(index, Some(target), None));
            }
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => {
                // An endless Range stops at the one item there is.
                let positions = if !crate::builtins::is_infinite_range(index) {
                    crate::runtime::value_to_list(index)
                } else if crate::vm::vm_var_index_ops::range_start_index(index) == 0 {
                    vec![Value::int(0)]
                } else {
                    Vec::new()
                };
                return self.type_object_element(target, &Value::array(positions), source);
            }
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                let mut elements = Vec::with_capacity(items.len());
                for item in items.iter() {
                    elements.push(self.type_object_element(
                        target,
                        &item.deref_container(),
                        source,
                    )?);
                }
                return Ok(Value::array(elements));
            }
            ValueView::Seq(body) if !body.view().is_item() => {
                let list = Value::array(crate::runtime::value_to_list(index));
                return self.type_object_element(target, &list, source);
            }
            _ => {
                let int =
                    self.try_compiled_method_or_interpret(index.clone(), "Int", Vec::new())?;
                crate::runtime::to_int(&Self::sink_failure_to_error(int)?)
            }
        };
        Ok(match (source, position) {
            (_, i) if i < 0 => crate::vm::vm_var_index_ops::make_scalar_effective_index_failure(i),
            (TypeObjectSource::Container, _) => self.missing_element_of_type(target),
            (TypeObjectSource::Value, 0) => target.clone(),
            (TypeObjectSource::Value, i) => {
                crate::vm::vm_var_index_ops::make_scalar_index_out_of_range_failure(i)
            }
        })
    }
}
