//! The name of an element operand in a "Use of uninitialized value" warning:
//! `@a[7]` / `%h{'k'}` for an element the aggregate does not hold, the bare
//! aggregate for one it does, and `element` for an array no variable was
//! declared as (`$r[0]`, `@m[1][2]`), as rakudo's descriptors say (#23062).
use super::vm_comparison_ops::{cmp_values, is_neg_inf, is_pos_inf, is_range_value};
use super::*;
use mutsu_core::operand_path::{self, OperandKey, OperandStep};

impl Interpreter {
    /// Keep the source cells of a default-order comparison for warnings.
    // Cost: as FETCH and cmp.
    pub(crate) fn cmp_sort_elements(
        &mut self,
        a: &Value,
        b: &Value,
    ) -> Result<Value, RuntimeError> {
        use super::vm_undefined_operands::is_undefined_operand;
        let left = self.auto_fetch_proxy(&a.deref_container())?;
        let right = self.auto_fetch_proxy(&b.deref_container())?;
        if is_undefined_operand(&left) || is_undefined_operand(&right) {
            self.cmp_undefined(left, right, Some([a, b]))
        } else {
            self.cmp_value(left, right)
        }
    }

    /// `cmp` with an undefined operand: a type object is itself, `Mu` has no
    /// candidate, a `Range` or `Complex` reads a number through `Num`, and
    /// anything else compares as `.Stringy`, where a type object is `""` with
    /// a warning (#23116).
    // Cost: as the operands' `.Stringy`.
    pub(super) fn cmp_undefined(
        &mut self,
        left: Value,
        right: Value,
        sources: Option<[&Value; 2]>,
    ) -> Result<Value, RuntimeError> {
        crate::vm::vm_undefined_operands::refuse_mu_operand("cmp", &left, &right)?;
        let same = match (left.view(), right.view()) {
            (ValueView::Package(a), ValueView::Package(b)) => a == b,
            (ValueView::Nil, ValueView::Nil) => true,
            _ => false,
        };
        if same {
            return Ok(runtime::make_order(std::cmp::Ordering::Equal));
        }
        if is_pos_inf(&left) || is_neg_inf(&left) || is_pos_inf(&right) || is_neg_inf(&right) {
            return Ok(runtime::make_order(cmp_values(&left, &right)));
        }
        let wants_number =
            |v: &Value| is_range_value(v) || matches!(v.view(), ValueView::Complex(..));
        for (operand, other) in [(&left, &right), (&right, &left)] {
            if wants_number(other)
                && let ValueView::Package(name) = operand.view()
                && let Some(err) =
                    crate::runtime::undefined_numeric::num_coercion_refusal(name.as_str())
            {
                return Err(err);
            }
        }
        let (left, right) = self.coerce_str_compare_sources(left, right, sources)?;
        let ord =
            Self::stringify_compare_operand(&left)?.cmp(&Self::stringify_compare_operand(&right)?);
        Ok(runtime::make_order(ord))
    }

    /// Finish binding a closure's arguments. A read-only WhateverCode
    /// parameter binds by value, but a coercion
    /// still warns with the argument's descriptor. Keep that name on a
    /// private readonly cell, leaving raw bindings and defined values alone.
    // Cost: O(p), p = parameters.
    pub(super) fn finish_closure_argument_binding(
        &mut self,
        code: &CompiledCode,
        params: &[crate::symbol::Symbol],
        args: &[Value],
    ) {
        self.finish_call_capture(args);
        if !code.is_whatever_code {
            return;
        }
        for (&param, arg) in params.iter().zip(args) {
            if let ValueView::ContainerRef(source) = arg.view()
                && let Some(name) = source.descriptor_name()
                && let Some(value) = self.env().get_sym_in_frame(param)
                && value.is_package_value()
            {
                let cell = crate::value::ContainerCell::new_readonly(value.clone());
                cell.name_once(name);
                self.env_mut()
                    .insert_sym(param, Value::container_ref(crate::gc::Gc::new(cell)));
            }
        }
    }

    /// The name of the element the encoded path `path` leads to; `None` when
    /// it has no container (a `List`'s element) or its hash has no name.
    // Cost: O(d), d = subscripts of the path; no user code runs.
    pub(super) fn element_operand_name(&self, path: &str) -> Option<String> {
        let (root, steps) = operand_path::decode(path)?;
        self.element_name(root, &steps)
    }

    /// Name the topic after the element `source` tags it as (`given @a[0]`),
    /// when it is a type object, the only topic a warning names.
    // Cost: O(1) for any other topic; `element_name` otherwise.
    pub(super) fn note_element_topic(
        &mut self,
        topic: &Value,
        source: Option<&(String, Vec<(Value, bool)>)>,
    ) {
        let Some((root, indices)) = source else {
            return;
        };
        if !Self::operand_value(topic.clone()).is_package_value() {
            return;
        }
        let texts: Vec<_> = indices
            .iter()
            .map(|(index, positional)| {
                let text = match Self::operand_value(index.clone()).view() {
                    ValueView::Int(i) => Some(i.to_string()),
                    ValueView::Str(text) => Some(text.to_string()),
                    _ => None,
                };
                (*positional, text)
            })
            .collect();
        let steps: Vec<_> = texts
            .iter()
            .map(|(positional, text)| {
                let key = text
                    .as_deref()
                    .map_or(OperandKey::FromEnd, OperandKey::Literal);
                (*positional, key)
            })
            .collect();
        self.topic_state.topic_owner = self.element_name(root, &steps).map(Into::into);
    }

    /// The name of the element `steps` lead to from the variable `root`.
    // Cost: O(d), d = subscripts; no user code runs.
    fn element_name(&self, root: &str, steps: &[OperandStep<'_>]) -> Option<String> {
        let ((positional, key), parents) = steps.split_last()?;
        let mut aggregate = Self::operand_value(self.current_scalar(root));
        if aggregate.is_nil()
            && let Some(attribute) = self.read_self_attr_cell(root)
        {
            aggregate = Self::operand_value(attribute);
        }
        for (_, key) in parents {
            let next = match (aggregate.view(), self.operand_key_text(&aggregate, key)) {
                (ValueView::Hash(map), Some(key)) => map.get(key.as_str()).cloned(),
                (ValueView::Array(items, _), Some(key)) => key
                    .parse()
                    .ok()
                    .and_then(|at: usize| items.get(at).cloned()),
                (_, None) => return None,
                _ => None,
            };
            aggregate = Self::operand_value(next.unwrap_or(Value::NIL));
        }
        let text = self.operand_key_text(&aggregate, key);
        let (base, exists) = match aggregate.view() {
            ValueView::Capture {
                positional: args,
                named,
            } => {
                let text = text?;
                let element = if *positional {
                    args.get(text.parse::<usize>().ok()?)?
                } else {
                    named.get(text.as_str())?
                };
                return list_element_name(&aggregate, element, 0);
            }
            ValueView::Array(items, kind) => {
                if !kind.is_real_array() {
                    // A `List` element is a container only when the list was
                    // built from a variable (`($u, 1)`), whose name it has.
                    let at: usize = text?.parse().ok()?;
                    let ValueView::ContainerRef(cell) = items.get(at)?.view() else {
                        return None;
                    };
                    return cell.descriptor_name().map(|name| name.resolve());
                }
                let base = items.descriptor_name.as_deref().unwrap_or("element");
                let at = text.as_ref().and_then(|key| key.parse().ok());
                let exists = at.map_or(*key == OperandKey::FromEnd, |at: usize| !items.hole_at(at));
                (base.to_string(), exists)
            }
            ValueView::Hash(map) => {
                // A hash reached otherwise than by its own variable has a
                // name rakudo makes up (`%ANON_VAR_751`).
                let base = match map.descriptor_name.as_deref() {
                    Some(name) if parents.is_empty() => name,
                    None if parents.is_empty() && root.starts_with('%') => root,
                    _ => return None,
                };
                let exists = match &text {
                    // An object hash stores its keys by identity.
                    Some(text) if map.key_type.is_some() => {
                        let held = ["Int", "Str"]
                            .iter()
                            .any(|of| map.contains_key(format!("{of}|{text}").as_str()));
                        if !held {
                            return Some(format!("element of {base}"));
                        }
                        true
                    }
                    Some(text) => map.contains_key(text.as_str()),
                    None => *key == OperandKey::FromEnd,
                };
                (base.to_string(), exists)
            }
            // A missing parent becomes an aggregate of the subscript's kind.
            ValueView::Nil | ValueView::Package(_) => ("element".to_string(), false),
            _ => return None,
        };
        if exists {
            return Some(base);
        }
        let key = text?;
        Some(if *positional {
            format!("{base}[{key}]")
        } else {
            format!("{base}{{'{key}'}}")
        })
    }

    /// Apply `op` to two elements of the lists `sources`, a warning about an
    /// undefined one naming the element as the plain infix would name it.
    /// `at` gives each element's index in its source.
    // Cost: O(1) over the operator when both elements are defined.
    pub(super) fn eval_infix_on_elements(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        pair: [&Value; 2],
        sources: [&Value; 2],
        at: [usize; 2],
    ) -> Result<Value, RuntimeError> {
        self.note_element_operands(op, pair, sources, at);
        let result = self.eval_infix_shape(op, pair[0], pair[1]);
        self.io.element_operand_names = None;
        result
    }

    /// Note the names of the elements `pair` for the operator that numifies
    /// them, when one is undefined (`IoState::element_operand_names`). The
    /// caller clears the note once the operator has run.
    // Cost: O(1).
    #[inline]
    pub(super) fn note_element_operands(
        &mut self,
        op: crate::compiled_operator::InfixRef<'_>,
        pair: [&Value; 2],
        sources: [&Value; 2],
        at: [usize; 2],
    ) {
        // `@a »+=» $p` applies `+`.
        let op = match op.split_first() {
            Some((crate::compiled_operator::MetaLayer::Assign, inner)) => inner,
            _ => op,
        };
        if !pair.iter().any(|element| {
            element.is_package_value()
                || element.is_container_ref() && element.deref_container().is_package_value()
        }) || !op
            .as_plain()
            .is_some_and(crate::vm::vm_undefined_operands::numifies_operands)
        {
            return;
        }
        let name = |side: usize| {
            list_element_name(sources[side], pair[side], at[side]).or_else(|| {
                // An operand that is no list: `@a »+» $p`.
                sources[side]
                    .with_deref(Value::is_package_value)
                    .then(|| self.numeric_operand_var_name(side))?
            })
        };
        self.io.element_operand_names = Some(Box::new([name(0), name(1)]));
    }

    /// `value` out of its containers.
    // Cost: O(1).
    fn operand_value(value: Value) -> Value {
        value.deref_container().descalarize().clone()
    }

    /// The text of a subscript's key, `None` for one that names no element.
    // Cost: O(|key|).
    fn operand_key_text(&self, aggregate: &Value, key: &OperandKey<'_>) -> Option<String> {
        match key {
            OperandKey::Literal(text) => Some((*text).to_string()),
            OperandKey::Variable(name, offset) => {
                let value = Self::operand_value(self.current_scalar(name));
                match value.view() {
                    ValueView::Int(i) => Some(i.checked_add(*offset)?.to_string()),
                    ValueView::Str(text) if *offset == 0 => Some(text.to_string()),
                    _ => None,
                }
            }
            OperandKey::OffsetFromEnd(n) => {
                let len = match aggregate.view() {
                    ValueView::Array(items, _) => items.len(),
                    ValueView::Capture { positional, .. } => positional.len(),
                    _ => return None,
                };
                Some(len.checked_sub(*n)?.to_string())
            }
            OperandKey::FromEnd => None,
        }
    }
}

/// The name rakudo's descriptor gives `element`, the one at `index` of `source`:
/// the variable a list literal's element is, the array (or, for an element
/// nothing was assigned to, `@a[index]`), or the hash. `source` is the element
/// itself for an operand that is no list (`@a »+» $v`).
// Cost: O(n), n = length of the name.
pub(crate) fn list_element_name(source: &Value, element: &Value, index: usize) -> Option<String> {
    match source.view() {
        ValueView::Array(items, kind) if kind.is_real_array() => {
            let base = items.descriptor_name.as_deref().unwrap_or("element");
            Some(if items.hole_at(index) {
                format!("{base}[{index}]")
            } else {
                base.to_string()
            })
        }
        ValueView::Hash(map) => map.descriptor_name.as_deref().map(str::to_string),
        _ => match element.view() {
            ValueView::ContainerRef(cell) => cell.descriptor_name().map(|name| name.resolve()),
            _ => None,
        },
    }
}
