//! The runtime half of the NQP container tests `nqp::iscont`,
//! `nqp::iscont_i` / `_n` / `_s` and `nqp::isrwcont` (ADR-11553 §3.2, #12673).
//!
//! The compiler (`compiler::nqp_container_test`) answers a native-typed
//! variable statically and hands everything else here as the operand's
//! `.VAR` (or, for an expression, the value itself) plus the variable's name
//! when there is one. These ops are exempt from the nqp boundary's Proxy
//! FETCH, so a `Proxy` or a native element reference arrives as itself.

use super::*;
use crate::value::ValueView;

/// The native kind (`'i'`, `'n'`, `'s'`) a native reference's class name
/// denotes: `IntPosRef`, `UIntLexRef`, `NumAttrRef`, `StrPosRef`, ...
// Cost: O(1).
fn native_ref_kind(class: &str) -> Option<char> {
    let stem = ["PosRef", "LexRef", "AttrRef", "MultidimRef"]
        .iter()
        .find_map(|suffix| class.strip_suffix(suffix))?;
    match stem {
        "Int" | "UInt" => Some('i'),
        "Num" => Some('n'),
        "Str" => Some('s'),
        _ => None,
    }
}

/// Whether `v` is a container and, if it is a native reference, its kind.
// Cost: O(1).
fn classify_container(v: &Value) -> (bool, Option<char>) {
    match v.view() {
        ValueView::Proxy { subclass, .. } => (
            true,
            subclass
                .as_ref()
                .and_then(|(name, _)| native_ref_kind(name.as_str())),
        ),
        ValueView::Instance { class_name, .. } => {
            let name = class_name.resolve();
            let kind = native_ref_kind(&name);
            (name == "Scalar" || name == "Proxy" || kind.is_some(), kind)
        }
        ValueView::Package(name) => (name == crate::sym!("Scalar"), None),
        // A shared element cell handed out as a value (an Array slot read
        // through `$!reified`, `atposref`) is that element's Scalar, and so is the
        // `.VAR` view of a cell (`@raw-slurpy[0].VAR`).
        ValueView::ContainerRef(_) | ValueView::ContainerView(_) => (true, None),
        _ => (false, None),
    }
}

/// The native kind a declared type stores.
// Cost: O(1).
fn native_kind_of_type(constraint: &str) -> Option<char> {
    if crate::runtime::native_types::is_native_int_type(constraint) {
        Some('i')
    } else if matches!(constraint, "num" | "num32" | "num64") {
        Some('n')
    } else if constraint == "str" {
        Some('s')
    } else {
        None
    }
}

impl Interpreter {
    /// One of the five container tests over its compiled operands: the
    /// operand (`.VAR` of an lvalue) and, for a variable, its name.
    // Cost: O(1); O(d) for an attribute, d = ancestors searched for its type.
    pub(crate) fn nqp_container_test(&mut self, op: &str, args: &[Value]) -> bool {
        let operand = args.first().cloned().unwrap_or(Value::NIL);
        let name = args.get(1).map(|n| n.to_string_value());
        let (is_container, kind) = classify_container(&operand);
        self.nqp_container_test_answer(op, name.as_deref(), is_container, kind)
    }

    /// The container test over an attribute's raw slot value (the compiler's
    /// first try for `nqp::iscont($!a)`, #18832): the answer the `.VAR` form
    /// would give, without building the `.VAR` object, or `None` when the slot
    /// holds something only the `.VAR` form classifies (a container, a Proxy,
    /// an aggregate, ...) and the compiled `.VAR` fallback must run.
    ///
    /// It mirrors the attribute rows of the `var-reflect` ladder
    /// (`call_method_mut_with_values`) for a plain value: an immutable
    /// binding, a term of the name or a bound-decont binding has no container;
    /// a cached `.VAR` object answers for itself; otherwise the descriptor
    /// would be a `Scalar`, or the native reference its declared type names.
    // Cost: O(1) expected: a few name-keyed env probes, no allocation.
    pub(crate) fn nqp_attr_slot_container_test(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Option<bool> {
        let [raw, name_value, ..] = args else {
            return None;
        };
        let ValueView::Str(name_guard) = name_value.view() else {
            return None;
        };
        let name: &str = name_guard.as_str();
        match raw.view() {
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::Package(_)
            | ValueView::Nil => {
                // An augmented core type may declare its own `VAR`.
                if self.native_lever_a_user_override_sym(raw, crate::sym!("VAR")) {
                    return None;
                }
            }
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                if attributes.as_map().contains_key(crate::sym!("__mutsu_var_target"))
                    || self.has_user_method_of(class_name, crate::sym!("VAR"))
                {
                    return None;
                }
            }
            _ => return None,
        }
        // The ladder's sigilless-parameter and term rows never match: an
        // attribute's local name starts with `!`, which no identifier does.
        let (is_container, kind) = if self.scalar_name_has_no_container(name) {
            (false, None)
        } else {
            let name_sym = crate::qualified::known_symbol(name);
            let bound_decont = self
                .env
                .get_sym(name_sym)
                .is_some_and(Self::binding_reads_bound_decont);
            let cached = self
                .env
                .get_sym(crate::meta_ns::MetaNs::VarMeta.key(name_sym))
                .cloned();
            match cached {
                // Whether the cached object or the bound value answers
                // depends on the descriptor name it was cached under.
                Some(_) if bound_decont => return None,
                Some(existing) => classify_container(&existing),
                None if bound_decont => (false, None),
                None => {
                    let class = self
                        .var_type_constraint(name)
                        .and_then(|tc| crate::native_types::native_lex_ref_class(&tc))
                        .unwrap_or("Scalar");
                    let kind = native_ref_kind(class);
                    (class == "Scalar" || kind.is_some(), kind)
                }
            }
        };
        // A slot `:=`-bound to a plain value is left to the `.VAR` form: its
        // readonly mark is not always visible from here (a `for` body).
        if is_container && self.private_attr_is_bound(Some(name)) {
            return None;
        }
        Some(self.nqp_container_test_answer(op, Some(name), is_container, kind))
    }

    /// The answer of container test `op` for an operand classified as
    /// `is_container` (of native `kind`), named `name` when it is a variable.
    // Cost: O(1); O(d) for an attribute, d = ancestors searched for its type.
    fn nqp_container_test_answer(
        &mut self,
        op: &str,
        name: Option<&str>,
        is_container: bool,
        mut kind: Option<char>,
    ) -> bool {
        // A native attribute's `.VAR` is its element container; its declared
        // type says which native kind lives there. Only the kind tests read it.
        let mut native_kind = |vm: &mut Self| {
            if is_container
                && kind.is_none()
                && let Some(attr) = name.and_then(|n| n.strip_prefix(['!', '.']))
            {
                kind = vm.native_attribute_kind(attr);
            }
            kind
        };
        match op {
            "iscont" => is_container,
            // A read-only binding (a plain parameter bound to the caller's
            // container) still has a container, but not a writable one.
            "isrwcont" => {
                is_container
                    && !self.private_attr_is_bound(name)
                    && name.is_none_or(|n| n.starts_with(['!', '.']) || !self.lexicals.is_readonly(n))
            }
            "iscont_i" => native_kind(self) == Some('i'),
            "iscont_n" => native_kind(self) == Some('n'),
            "iscont_s" => native_kind(self) == Some('s'),
            _ => false,
        }
    }

    /// Whether `$!attr` of the current invocant was bound (`:=`) to a plain
    /// value, which leaves it without a writable container.
    // Cost: O(1).
    pub(crate) fn private_attr_is_bound(&self, name: Option<&str>) -> bool {
        let Some(attr) = name.and_then(|n| n.strip_prefix('!')) else {
            return false;
        };
        let Some(invocant) = self.frame_invocant() else {
            return false;
        };
        let marker = crate::meta_ns::MetaNs::BoundAttr.key_for_str(attr);
        self.with_self_attr(
            &invocant,
            None,
            crate::symbol::Symbol::intern(attr),
            true,
            '$',
            // `with_self_attr` already holds the cell's read guard and hands
            // over its map. Asking the cell again took a second read lock on
            // the same `RwLock`, which blocks behind a writer queued on another
            // thread (an attribute `⚛++`/`nqp::atomicinc_i`) while that writer
            // waits on the first read: a deadlock (#17723, ParaSeq `.map`).
            |_, map, _| map.contains_key(marker),
        )
        .unwrap_or(false)
    }

    /// The native kind of attribute `attr` of the current invocant's class.
    // Cost: O(d), d = ancestors of the class.
    fn native_attribute_kind(&self, attr: &str) -> Option<char> {
        let invocant = self.frame_invocant()?;
        let class = match invocant.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            ValueView::Package(name) => name.resolve(),
            _ => return None,
        };
        let constraint = self.get_attr_type_constraint(&class, attr)?;
        native_kind_of_type(&constraint)
    }

    /// Whether nqp op `id` must see its operands unFETCHed: the container
    /// tests ask about the `Proxy` itself, and `decont` hands it back unfetched
    /// (rakudo; AttrX::Mooish's FETCH relies on it); the attribute ops take the object they
    /// read or write as it is, and `bindattr` stores its value operand as it is, so
    /// a `Proxy` becomes the attribute's container.
    // Cost: O(1).
    pub(crate) fn nqp_op_keeps_proxy_operands(id: u16) -> bool {
        matches!(
            crate::runtime::nqp_op_ids::nqp_op_name(id),
            "iscont" | "iscont_i" | "iscont_n" | "iscont_s" | "isrwcont" | "decont" | "istype_nd"
            | "getattr" | "getattr_i" | "getattr_n" | "getattr_s"
            | "bindattr" | "bindattr_i" | "bindattr_n" | "bindattr_s" | "p6bindattrinvres"
        )
    }
}
