use super::methods_object_attr_constraints::scalar_attr_display;
use super::*;
use crate::symbol::Symbol;

impl Interpreter {


    /// The type check — and the native-width narrowing — every attribute store
    /// applies to the value on its way in. Returns the value as the attribute
    /// will actually hold it.
    ///
    /// One rule, two callers: the generated public accessor
    /// (`$obj.attr = v`) and the hand-written `is rw` method that exposes the
    /// same attribute (`method acc is rw { $!attr }`; `$obj.acc = v`). An
    /// `is rw` method over a bare `$!attr` *is* an accessor, so the two must
    /// agree — the method store used to skip the check entirely, letting
    /// `$obj.acc = "str"` land a `Str` in a `has Int $.n`.
    ///
    /// The narrowing step is the same one the ordinary local-slot store runs
    /// after its own type check (`exec_set_local_op_inner`, which calls
    /// [`Interpreter::wrap_native_int_by_constraint`] on every typed store), and
    /// it has to be here for the same reason the type check does:
    /// `type_matches_value` accepts any `Int` for a native-int constraint, so
    /// `260` passes for a `uint8` and nothing else on this path would ever
    /// narrow it. Without it `$obj.v = 260` left `260` in a `has uint8 $.v`
    /// where `my uint8 $x = 260` gave `4` (#9022). It also covers `num32`'s
    /// store-time truncation to single precision.
    ///
    /// `Nil` is exempt: it never reaches the attribute, because
    /// [`Self::attr_store_nil_default`] replaces it with the declared default
    /// or the declared type object first.
    pub(crate) fn check_attr_store_type(
        &mut self,
        class_name: &str,
        attr: &str,
        attr_sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // For `@`/`%` attributes the constraint applies to the elements, not to
        // the container being stored; those checks live at the call sites.
        if !matches!(attr_sigil, '$' | '&') {
            return Ok(value);
        }
        let Some(type_constraint) = self
            .get_attr_type_constraint(class_name, attr)
            .or_else(|| (attr_sigil == '&').then(|| "Callable".to_string()))
        else {
            if value.is_nil() {
                return Ok(value);
            }
            return self.check_attr_store_where(class_name, attr, attr_sigil, value);
        };
        // A native attribute holds no type object: `$o.x = Any` (or `Nil`)
        // into a `has int32 $.x is rw` dies with the unbox refusal, as the
        // same store to a `my int32` variable or to `$!x` does.
        if let Some(stored) = self.types.native_store_value(&type_constraint, &value) {
            return self.check_attr_store_where(class_name, attr, attr_sigil, stored?);
        }
        // The declared `:D` / `:U` smiley is part of the constraint a store
        // enforces. `Nil` resets the attribute, which a `:D` one cannot hold.
        let type_constraint = self.attribute_reported_constraint(class_name, attr, &type_constraint);
        if value.is_nil() {
            // `is default(...)` is what `Nil` resets to; only without one is the
            // reset to the (undefined) type object refused.
            if self.is_definite_constraint(&type_constraint)
                && self
                    .class_attribute_default_with_role_fallback(class_name, attr)
                    .is_none()
            {
                let nominal = self.attr_type_object_name(&type_constraint);
                let err = self.type_check_assignment_failure(
                    &scalar_attr_display(attr_sigil, attr),
                    &type_constraint,
                    &Value::package(Symbol::intern(&nominal)),
                );
                return Err(self.with_attribute_complaint(class_name, attr, err));
            }
            return Ok(value);
        }
        // A coercion type converts what is stored (`has Int() $.x is rw`). The
        // Failure a conversion answers is stored as it is, as a variable of the
        // type holds it.
        let coerces =
            attr_sigil == '$' && crate::runtime::types::is_coercion_constraint(&type_constraint);
        if coerces && crate::runtime::types::is_failure_value(&value) {
            return Ok(value);
        }
        // The declaration recorded a lexical type by its storage name, so a
        // plain spelling is the package's type, whatever `my` type of that
        // spelling the storing scope declares (#23111).
        if self.declared_type_accepts(&type_constraint, &value)? || self.is_container_subclass(&type_constraint) {
            let value = Self::wrap_native_int_by_constraint(&type_constraint, value)?;
            let value = self.coerced_element(&type_constraint, value)?;
            if coerces && crate::runtime::types::is_failure_value(&value) {
                return Ok(value);
            }
            return self.check_attr_store_where(class_name, attr, attr_sigil, value);
        }
        let err = self.typecheck_assignment_failure(
            &type_constraint,
            &value,
            Some(&scalar_attr_display(attr_sigil, attr)),
        );
        Err(self.with_attribute_complaint(class_name, attr, err))
    }

    /// The attribute's own `where` clause, checked after its type accepted the
    /// value: `has Int $.x is rw where * > 0; $o.x = -3` dies with rakudo's
    /// `expected <anon> but got Int (-3)`, the same check a `$!x = v` inside a
    /// method gets (`check_scalar_attr_where_on_assign`).
    // Cost: O(M + P), M = MRO length, P = cost of the predicate.
    /// Whether [`Self::check_attr_store_type`] has anything to check for a
    /// `$` attribute: a declared type constraint or a `where` clause. When it
    /// has neither, that check returns its value unchanged whatever the value
    /// is, so a caller may skip it. Both facts are class shape.
    // Cost: O(d), d = classes in the MRO (the walks the check itself makes).
    pub(crate) fn attr_store_has_constraint(&mut self, class_name: &str, attr: &str) -> bool {
        self.get_attr_type_constraint(class_name, attr).is_some()
            || self.class_attr_where_constraint(class_name, attr, '$').is_some()
    }

    fn check_attr_store_where(
        &mut self,
        class_name: &str,
        attr: &str,
        attr_sigil: char,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some((pred, scope)) = self.class_attr_where_constraint(class_name, attr, attr_sigil)
        else {
            return Ok(value);
        };
        if self.check_attribute_where_constraint(&pred, &value, scope)? {
            return Ok(value);
        }
        let err = self.type_check_assignment_failure(&scalar_attr_display(attr_sigil, attr), "<anon>", &value);
        Err(self.with_attribute_complaint(class_name, attr, err))
    }

    /// Itemize the value a `$`-sigil attribute store is about to commit.
    ///
    /// A `$` attribute IS a Scalar container, so an Array/Hash/Seq/Slip stored
    /// into it renders with the itemizing `$` prefix and stops flattening under
    /// the single-argument rule — exactly what `my $x = [1, 2, 3]` produces.
    /// The ordinary local-slot store gets that from `itemize_scalar_store`; the
    /// accessor store did not, so `$obj.x = {a => 1}` read back as `{:a(1)}`
    /// where rakudo gives `${:a(1)}`, and `my @flat = $obj.x` spread a
    /// `$`-held Array into three elements instead of one (#9023).
    ///
    /// `@`/`%` attributes are containers in their own right and must NOT be
    /// itemized: `$obj.h = {e => 5}` on a `has %.h` stays `{:e(5)}`.
    ///
    /// Shared by the generated accessor store and the `is rw` method store for
    /// the same reason [`Self::check_attr_store_type`] and
    /// [`Self::attr_store_nil_default`] are: they are two spellings of one
    /// accessor, and a rule that lives in only one of them is a divergence
    /// waiting to be reported. Also applied to a `has $.x = <default>`
    /// initializer's evaluated value at every construction site that seeds an
    /// attribute cell directly (`dispatch_new`'s pre- and post-BUILD fills,
    /// `dispatch_bless`, and the native default-constructor fast path) — those
    /// sites are not reachable from `assign_method_lvalue_with_values`, so an
    /// object read back `{:a(1)}` for a still-default attribute where the same
    /// value read `${:a(1)}` once written through the accessor (#9040).
    pub(crate) fn itemize_attr_store_value(attr_sigil: char, value: Value) -> Value {
        if attr_sigil != '$' {
            return value;
        }
        Self::itemize_scalar_store_value(value)
    }

    /// Read-side counterpart of [`Self::itemize_attr_store_value`]: the value
    /// a GENERATED public accessor call (`self.x`, `$obj.x`) hands back for a
    /// `$`-sigil attribute. This also unwraps a stored itemized Seq or List
    /// without consuming its iterator.
    ///
    /// Raku's generated accessor decontainerizes its result — `self.a` is
    /// NOT itemized, only `$.a` (defined as `self.a.item`) is
    /// (`Language/objects.rakudoc`: "there is a difference between `self.a`
    /// and `$.a`, since the latter will itemize"). So `has $.x = (1, 2, 3)`
    /// iterates three times under `.say for self.x` but once under `.say for
    /// $.x`. A hand-written method that returns `$!attr` directly is
    /// unaffected — it is not the generated accessor, and preserves whatever
    /// item-ness the store put there (`method y { $!x }` on a constructor-set
    /// `has $.x` sees the Scalar the store itemized).
    ///
    /// The read makes an empty `@` or `%` container exist, so that a later
    /// `clone` shares it (#24051).
    // Cost: O(1).
    pub(crate) fn accessor_read_value(attr_sigil: char, value: Value) -> Value {
        if attr_sigil != '$' {
            value.note_read_empty();
            return value;
        }
        // Only an Array, a Hash, a Seq, a Slip or an iterable object changes: every
        // other kind passes through from the tag, and an Array takes its arm
        // through the typed peek (ADR-22594).
        let array_bare = value.as_array().map(|(items, kind)| {
            if items.items().is_empty() {
                items.which_id.note_vivified();
            }
            kind.is_itemized()
                .then(|| Value::array_with_kind(items.clone(), kind.decontainerize()))
        });
        if let Some(bare) = array_bare {
            return bare.unwrap_or(value);
        }
        if value.instance_is_itemized() {
            return value.with_instance_itemized(false);
        }
        if value.slip_is_itemized() {
            return value.with_slip_itemized(false);
        }
        if !value.is_hash_view_value() && !value.is_seq_value() {
            return value;
        }
        value.note_read_empty();
        match value.view() {
            ValueView::Array(items, kind) if kind.is_itemized() => {
                Value::array_with_kind(items.clone(), kind.decontainerize())
            }
            ValueView::Hash(_) if value.hash_is_itemized() => value.with_hash_itemized(false),
            ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemSeq => {
                Value::seq_body(body.as_bare_seq_view())
            }
            ValueView::Seq(body) if body.view() == crate::value::SeqView::ItemList => {
                Value::seq_body(body.as_list_view())
            }
            _ => value,
        }
    }

    /// Whether `target.method` (about to be assigned through, e.g.
    /// `$obj.method = value`) is a `$`-sigil attribute accessor -- either the
    /// generated public accessor for `has $.method`, or a hand-written
    /// `is rw` method whose body is a bare `$!method`-shaped attribute
    /// (see [`crate::runtime::methods_mut_rw_attr::rw_method_attribute_target`]).
    ///
    /// `false` on anything this can't positively identify as a `$` target
    /// (a non-instance target, an unresolvable method, a container-sigil
    /// attribute, a differently-named custom accessor whose body isn't a
    /// bare attribute read). The one caller
    /// (`builtin_assign_method_lvalue`) treats `false` as "assume `@`/`%`
    /// and reify/coerce a Seq/Slip rvalue as before" -- the safe default is
    /// the OLD behavior, not "definitely not `$`".
    pub(crate) fn method_lvalue_is_scalar_attr(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
    ) -> bool {
        self.method_lvalue_scalar_attr_name(target, method, method_args)
            .is_some()
    }

    /// Write an element-store result (`$obj.w[0] = 9` rebuilds the container
    /// and writes it back through the accessor) THROUGH a `$` attribute's
    /// `=` value-share cell (Slice 2e, `vm/vm_attr_share.rs`) instead of
    /// rebinding the attribute: an element store mutates the shared Array/Hash,
    /// so the source variable holding the same cell must observe it. `false`
    /// (nothing written) when the attribute holds no share cell.
    // Cost: O(m + a), m = MRO length, a = attributes of the class.
    pub(crate) fn store_through_attr_value_share(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
        updated: &Value,
    ) -> bool {
        let Some(attr) = self.method_lvalue_scalar_attr_name(target, method, method_args) else {
            return false;
        };
        let ValueView::Instance { attributes, .. } = target.view() else {
            return false;
        };
        let private_key = format!("{attr}!");
        let map = attributes.as_map();
        let Some(slot) = map
            .get(attr.as_str())
            .or_else(|| map.get(private_key.as_str()))
            .filter(|slot| slot.container_ref_is_itemized())
        else {
            return false;
        };
        let ValueView::ContainerRef(cell) = slot.view() else {
            return false;
        };
        let cell = cell.clone();
        drop(map);
        // The rebuilt container came from the `$`-itemized accessor read; the
        // cell holds the source's own (un-itemized) holder word.
        Value::store_through_cell(&cell, &updated.clone().deitemize_element());
        true
    }

    /// The attribute NAME (sigil-less, e.g. `w` for `$!w`) behind a `$`-sigil
    /// accessor that `target.method = value` assigns through, or `None` when
    /// [`Self::method_lvalue_is_scalar_attr`] would answer `false`.
    // Cost: O(m + a), m = MRO length, a = attributes of the class.
    pub(crate) fn method_lvalue_scalar_attr_name(
        &mut self,
        target: &Value,
        method: &str,
        method_args: &[Value],
    ) -> Option<String> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let class_name = class_name.resolve();
        // A probe: this only names the attribute an assignment stores
        // through; the assignment's own method call resolves (and reports a
        // dying `where` clause) itself.
        if let Some(def) = self
            .resolve_method(&class_name, method, method_args, target)
            .ok()
            .flatten()
        {
            return match rw_method_attribute_target(&def.body) {
                Some((name, '$')) => Some(name),
                _ => None,
            };
        }
        self.types.collect_class_attributes(&class_name)
            .iter()
            .any(|attr| attr.name == method && attr.sigil == '$')
            .then(|| method.to_string())
    }

    /// What assigning `Nil` to attribute `attr` actually stores.
    ///
    /// Raku's `=` restores a container's *default* when handed `Nil`: the
    /// `is default(...)` value when the declaration has one, otherwise the
    /// declared type object (`A` for `has A $.a`) — and `Any` for an untyped
    /// scalar attribute, which is what an untyped `Scalar` container defaults
    /// to. Anything but `Nil` passes straight through.
    ///
    /// Shared by the accessor store and the `is rw` method store for the same
    /// reason [`Self::check_attr_store_type`] is: they are two spellings of one
    /// accessor. The method store used to apply only the `is default(...)` half
    /// (so `$obj.acc = Nil` left a literal `Nil` in a typed attribute), and the
    /// accessor store only the typed half (so an *untyped* attribute kept `Nil`
    /// instead of resetting to `Any`).
    pub(crate) fn attr_store_nil_default(
        &mut self,
        class_name: &str,
        attr: &str,
        attr_sigil: char,
        value: Value,
    ) -> Value {
        if !value.is_nil() {
            return value;
        }
        if let Some(def) = self.class_attribute_default_with_role_fallback(class_name, attr) {
            return def;
        }
        // An `@`/`%` attribute's Nil decay is the container's own business
        // (`decay_nil_container_elements`), not a type-object reset.
        if !matches!(attr_sigil, '$' | '&') {
            return value;
        }
        let type_name = self
            .get_attr_type_constraint(class_name, attr)
            .unwrap_or_else(|| if attr_sigil == '&' { "Callable" } else { "Any" }.to_string());
        // A coercion-typed attribute (`has Str() $.x`) resets to its target
        // type object (`Str`), not the `Str()` coercion type itself.
        let type_name = match crate::runtime::types::parse_coercion_type(&type_name) {
            Some((target, _src)) => target.to_string(),
            None => type_name,
        };
        Value::package(Symbol::intern(&type_name))
    }

    /// Detect an `is rw` method whose body returns an *indexed* attribute
    /// element — `@!attr[$param]` or `%!attr{$param}` — where the index/key is
    /// a single positional parameter. Returns `(attr_name, param_name,
    /// is_positional)`. Such a method exposes the element as a writable lvalue,
    /// so `$obj.at($i) = v` assigns into the attribute container's element.
    /// (The simpler `{ $!attr }` form is handled by
    /// `rw_method_attribute_target`.)
    pub(crate) fn rw_method_indexed_attr_target(body: &[Stmt]) -> Option<(String, String, bool)> {
        let first = body.iter().find(|s| !s.is_marker())?;
        let expr = match first {
            Stmt::Expr(e) | Stmt::Return(e) => e,
            _ => return None,
        };
        // Unwrap `return-rw EXPR`.
        let expr = match expr {
            Expr::Call { name, args, .. } if *name == crate::sym!("return-rw") && args.len() == 1 => &args[0],
            other => other,
        };
        if let Expr::Index {
            target,
            index,
            is_positional, ..
        } = expr
            && let Expr::Var(param) = index.as_ref()
        {
            // `@!attr[...]` parses as `ArrayVar("!attr")`, `%!attr{...}` as
            // `HashVar("!attr")`.
            let attr = match target.as_ref() {
                Expr::ArrayVar(a) | Expr::HashVar(a) if a.starts_with('!') && a.len() > 1 => {
                    &a[1..]
                }
                _ => return None,
            };
            return Some((attr.to_string(), param.clone(), *is_positional));
        }
        None
    }



    /// Assign `value` into element `index_value` of the array/hash attribute
    /// `attr_name` on the instance, then write the updated instance back through
    /// `target_var`. Backs `$obj.rw-method(idx) = value` where the method
    /// returns `@!attr[idx]` / `%!attr{key}`.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn assign_rw_indexed_attr(
        &mut self,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
        class_name: Symbol,
        target_id: u64,
        target_var: Option<&str>,
        attr_name: &str,
        index_value: Value,
        is_positional: bool,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let mut updated = attributes.to_map();
        let container = updated.get(attr_name).cloned().unwrap_or(Value::NIL);
        let (new_container, value) = if is_positional {
            let idx = crate::runtime::utils::to_int(&index_value);
            let (mut data, kind) = match container.view() {
                ValueView::Array(items, kind) => ((**items).clone(), kind),
                ValueView::Nil => (
                    crate::value::ArrayData::new(Vec::new()),
                    crate::value::ArrayKind::Array,
                ),
                _ => {
                    return Err(RuntimeError::assignment_ro_typename(
                        &crate::value::what_type_name(&container),
                        &value.to_string_value(),
                    ));
                }
            };
            if idx < 0 {
                return Err(RuntimeError::new(format!(
                    "Index {} out of range for rw element assignment",
                    idx
                )));
            }
            let idx = idx as usize;
            if idx >= data.items().len() {
                data.resize(idx + 1, Value::NIL);
            }
            let value = self.element_nil_reset(&container, data.get(idx), value);
            // `element_nil_reset` above decayed a `Nil`.
            data.replace_elem_raw(idx, value.clone());
            (Value::array_with_kind(crate::gc::Gc::new(data), kind), value)
        } else {
            let key = index_value.to_string_value();
            let mut data = match container.view() {
                ValueView::Hash(items) => (**items).clone(),
                ValueView::Nil => crate::value::HashData::new(ValueMap::default()),
                _ => {
                    return Err(RuntimeError::assignment_ro_typename(
                        &crate::value::what_type_name(&container),
                        &value.to_string_value(),
                    ));
                }
            };
            let value = self.element_nil_reset(&container, data.map.get(&key), value);
            crate::value::Value::hash_insert_through(&mut data.map, key, value.clone());
            (Value::hash_with_data(crate::gc::Gc::new(data)), value)
        };
        updated.insert(attr_name.to_string(), new_container);
        if let Some(var_name) = target_var {
            self.env.insert(
                var_name.to_string(),
                Value::write_back_sharing(attributes, class_name, updated, target_id),
            );
        }
        Ok(value)
    }
}

/// Whether a statement is (or returns) an explicit `return-rw ...` call.
pub(crate) fn stmt_contains_return_rw_call(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Expr(expr) | Stmt::Return(expr) => {
            matches!(expr, Expr::Call { name, .. } if *name == crate::sym!("return-rw"))
        }
        _ => false,
    }
}

/// The attribute an `is rw` method exposes as its assignable lvalue: the
/// bare `$!attr`/`@!attr`/`%!attr` (or `return-rw` of one) its body
/// evaluates to. Returns the attribute name and its sigil.
///
/// An `is rw` routine returns its *last* expression's container, so the
/// last statement is what decides — the earlier ones are ordinary code that
/// still has to run (HTTP::Request's
/// `multi method scheme(--> Str:D) is rw { without $!scheme { … }; $!scheme }`
/// lazily defaults the attribute before exposing it). Every caller invokes
/// the method anyway to read its current value, so those side effects
/// happen. An explicit `return-rw $!attr` anywhere in the body also counts:
/// it decides the return value wherever it sits.
pub(crate) fn rw_method_attribute_target(body: &[Stmt]) -> Option<(String, char)> {
    let significant = || body.iter().filter(|s| !s.is_marker());
    let last = significant().next_back()?;
    let extract_attr = |expr: &Expr| -> Option<(String, char)> {
        match expr {
            Expr::Var(name) if name.starts_with('!') && name.len() > 1 => {
                Some((name[1..].to_string(), '$'))
            }
            Expr::ArrayVar(name) if name.starts_with('!') && name.len() > 1 => {
                Some((name[1..].to_string(), '@'))
            }
            Expr::HashVar(name) if name.starts_with('!') && name.len() > 1 => {
                Some((name[1..].to_string(), '%'))
            }
            Expr::Call { name, args, .. } if *name == crate::sym!("return-rw") && args.len() == 1 => {
                match &args[0] {
                    Expr::Var(attr) if attr.starts_with('!') && attr.len() > 1 => {
                        Some((attr[1..].to_string(), '$'))
                    }
                    Expr::ArrayVar(attr) if attr.starts_with('!') && attr.len() > 1 => {
                        Some((attr[1..].to_string(), '@'))
                    }
                    Expr::HashVar(attr) if attr.starts_with('!') && attr.len() > 1 => {
                        Some((attr[1..].to_string(), '%'))
                    }
                    _ => None,
                }
            }
            _ => None,
        }
    };
    let attr_of = |stmt: &Stmt| match stmt {
        Stmt::Expr(expr) | Stmt::Return(expr) => extract_attr(expr),
        _ => None,
    };
    attr_of(last).or_else(|| {
        significant()
            .find(|s| stmt_contains_return_rw_call(s))
            .and_then(attr_of)
    })
}

/// Detect an `is rw` method whose body returns an indexed element of the
/// invocant itself — `self[EXPR]` (or `self{EXPR}`) — as happens in an
/// `is Array` subclass accessor (`method z() is rw { self[2] }`). Returns
/// `(index_expr, is_positional)`; the element lives in the instance's
/// backing `__mutsu_array_storage`, so `$obj.z = v` writes `storage[2]`.
pub(crate) fn rw_method_self_index_target(body: &[Stmt]) -> Option<(Expr, bool)> {
    let first = body.iter().find(|s| !s.is_marker())?;
    let expr = match first {
        Stmt::Expr(e) | Stmt::Return(e) => e,
        _ => return None,
    };
    let expr = match expr {
        Expr::Call { name, args, .. } if *name == crate::sym!("return-rw") && args.len() == 1 => &args[0],
        other => other,
    };
    if let Expr::Index {
        target,
        index,
        is_positional, ..
    } = expr
        && matches!(target.as_ref(), Expr::BareWord(w) | Expr::Var(w) if w == "self")
    {
        return Some(((**index).clone(), *is_positional));
    }
    None
}

/// Store `new_value` into the container the attribute `existing` already
/// holds, keeping that container's identity. Returns `false` when the two
/// are not the same kind of container, in which case the caller falls back
/// to rebinding the attribute.
///
/// `method items { @!items }` hands back the attribute's own Array -- in
/// raku it *is* that object -- so `$obj.items = LIST` and
/// `$obj.items[$i] = v` store INTO that container; they do not rebind the
/// attribute to a fresh one. mutsu rebuilt the whole attribute map around a
/// new node instead, which was wrong twice over:
///
/// - every alias went stale: `my @a := $obj.items; $obj.items = (1,2,3)`
///   left `@a` empty where raku shows `[1 2 3]`;
/// - the container node moved on every write, so the ADR-0068 element-store
///   guard -- which keys on the container node when the container is not
///   celled -- locked a different stripe each time and excluded nothing.
///   Twenty threads writing 1000 distinct indices through such an accessor
///   landed 304-543 of them (rakudo: 1000), and the whole-map commit in
///   `write_back_sharing` clobbered concurrent writes to *other* attributes
///   as well. Storing in place removes both the stale map copy and the
///   moving key.
///
/// The auto-generated accessor for the same attribute already behaved this
/// way, which is why `has @.seen` was measured clean at 0/240 while
/// `method seen { @!seen }` lost half its writes.
pub(crate) fn store_into_attr_container(existing: &Value, new_value: &Value) -> bool {
    match (existing.view(), new_value.view()) {
        (ValueView::Array(dst, _), ValueView::Array(src, _)) => {
            if crate::gc::Gc::ptr_eq(&dst, &src) {
                return true;
            }
            let _guard =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, existing);
            unsafe { crate::value::gc_contents_mut(&dst) }.adopt_state_from(&src);
            true
        }
        (ValueView::Array(dst, _), ValueView::Seq(_) | ValueView::Slip(_)) => {
            let coerced = crate::runtime::utils::coerce_to_array(new_value.clone());
            let ValueView::Array(src, _) = coerced.view() else {
                return false;
            };
            if crate::gc::Gc::ptr_eq(&dst, &src) {
                return true;
            }
            let _guard =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, existing);
            unsafe { crate::value::gc_contents_mut(&dst) }.adopt_state_from(&src);
            true
        }
        (ValueView::Hash(dst), ValueView::Hash(src)) => {
            if crate::gc::Gc::ptr_eq(&dst, &src) {
                return true;
            }
            let _guard =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, existing);
            unsafe { crate::value::gc_contents_mut(&dst) }.adopt_state_from(&src);
            true
        }
        _ => false,
    }
}
