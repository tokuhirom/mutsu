//! `nqp::box_*` into a class, and `nqp::unbox_*` out of one (#11209).
//!
//! MoarVM's `box_i`/`box_n`/`box_s`/`box_u` allocate an object of the type
//! operand and put the native value wherever that type keeps one, and the
//! `unbox_*` ops read it back:
//!
//! - a class with an `is box_target` attribute (`has int $!value is box_target`)
//!   stores the value in that attribute ([`super::box_target`]);
//! - an object of a `CStr` REPR class owns a C string ([`super::cstr_repr`]);
//! - a user class inheriting `Int`/`Num`/`Str` keeps it in the payload
//!   attribute its `.new` seeds.
//!
//! mutsu's `Int`, `Num` and `Str` are the values themselves, so an op whose type
//! operand is one of those, or a class with no boxing of its own, keeps
//! answering the plain value: both functions here answer `None` for it and the
//! op carries on with what it always did. Each op keeps only that one fall
//! through; the rule itself lives here once.

use super::*;
use crate::value::numeric_payload::{INT_PAYLOAD, NUM_PAYLOAD, STR_PAYLOAD, numeric_payload_of};

/// The `nqp::unbox_s` / `unbox_i` / `unbox_n` refusal of a type object, which
/// boxes no value: `Cannot unbox a type object (T) to <what>.`, `what` being
/// `a str`, `an int` or `a num`. `Nil` is a type object too (#21018). `None`
/// for any other value (#12911).
// Cost: O(1).
pub(crate) fn unbox_type_object_error(v: &Value, what: &str) -> Option<RuntimeError> {
    let name = match v.view() {
        ValueView::Package(name) => crate::value::user_facing_type_name(name.as_str()).into_owned(),
        ValueView::Nil => "Nil".to_string(),
        _ => return None,
    };
    Some(RuntimeError::new(format!(
        "Cannot unbox a type object ({name}) to {what}."
    )))
}

/// What rakudo's unbox refusal names for a native scalar type: `int` for a
/// signed integer type, `an unsigned int` for an unsigned one, `a num`,
/// `a str`. `None` for a non-native type.
// Cost: O(1).
pub(crate) fn native_unbox_target(constraint: &str) -> Option<&'static str> {
    if crate::runtime::native_types::is_native_int_type(constraint) {
        let unsigned = constraint.starts_with('u') || matches!(constraint, "byte" | "size_t");
        Some(if unsigned { "an unsigned int" } else { "int" })
    } else if matches!(constraint, "num" | "num32" | "num64") {
        Some("a num")
    } else if constraint == "str" {
        Some("a str")
    } else {
        None
    }
}

/// Whether `val` is `nqp::null_s`, which a native slot of the kind `what` (as
/// [`native_unbox_target`] names it) holds as it is.
// Cost: O(1).
pub(crate) fn is_null_string(what: &str, val: &Value) -> bool {
    what == "a str"
        && matches!(val.view(), ValueView::Package(name) if name == crate::sym!("VMNullStr"))
}

/// The refusal of `val` by a parameter of the native type `constraint`, which
/// unboxes what it is given: a type object has nothing in it, and a value of
/// another kind does not unbox. `None` for no native type, and for a number or
/// a string of its kind.
// Cost: O(n), n = length of the type names.
pub(crate) fn native_param_refusal(constraint: &str, val: &Value) -> Option<RuntimeError> {
    let target = native_unbox_target(constraint)?;
    let val = val.deref_container();
    if is_null_string(target, &val) {
        return None;
    }
    if let Some(error) = unbox_type_object_error(&val, target) {
        return Some(error);
    }
    let kind = match target {
        "a num" => "number",
        "a str" => "string",
        "int" => "integer",
        _ => "unsigned integer",
    };
    let of_its_kind = match kind {
        "number" => val.as_num().is_some(),
        "string" => matches!(val.view(), ValueView::Str(_)),
        _ => matches!(val.view(), ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_)),
    };
    (!of_its_kind).then(|| {
        RuntimeError::new(format!(
            "This type cannot unbox to a native {kind}: P6opaque, {}",
            crate::value::type_name::unbox_debug_name(&val)
        ))
    })
}

impl Interpreter {

    /// `nqp::box_{i,n,s,u}($value, $type)` when `$type` is a class that boxes
    /// into its own storage. `None` leaves the op to its plain-value answer.
    /// A declared box target (`is box_target`, `CStr`) wins over the payload
    /// of an inherited native scalar, as MoarVM's REPR does.
    // Cost: O(1) for a built-in type operand while no `is box_target` attribute
    // or `CStr` class is declared; else O(d + a), d = MRO length (cached),
    // a = attributes of the class (one `nqp::create`).
    pub(crate) fn box_native_into_class(
        &mut self,
        ty: Option<&Value>,
        value: Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let ty = ty?;
        if let Some(boxed) = crate::runtime::boot_scalar::box_boot_scalar(ty, &value) {
            return Some(Ok(boxed));
        }
        if let Some(boxed) = self.box_into_declared_storage(ty, &value) {
            return Some(boxed);
        }
        self.box_into_scalar_subclass(ty, &value)
    }

    /// The `is box_target` attribute or `CStr` C string of `ty`, if it has one.
    // Cost: O(1) while no `is box_target` attribute or `CStr` class is declared;
    // else O(a), a = attributes of the class (one `nqp::create`), plus the
    // MRO walk of `box_target_attr_of_class`.
    fn box_into_declared_storage(
        &mut self,
        ty: &Value,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Package(name) = ty.view() else {
            return None;
        };
        {
            let reg = self.types.registry();
            if reg.cstr_classes.is_empty() && reg.box_target_attrs.is_empty() {
                return None;
            }
        }
        if self.types.registry().cstr_classes.contains(name.as_str()) {
            return Some(match value.view() {
                ValueView::Str(_) => self.box_str_into_cstr(ty, &value.to_string_value()),
                // MoarVM's CStr REPR boxes strings only.
                _ => Err(RuntimeError::new(format!(
                    "{} is a CStr representation and boxes only a str",
                    name.as_str()
                ))),
            });
        }
        let attr = self.types.box_target_attr_of_class(name.as_str())?;
        Some(self.nqp_create(ty.clone()).and_then(|object| {
            crate::runtime::nqp_ops_builtin::nqp_bindattr_value("bindattr", &object, &attr, value.clone())?;
            Ok(object)
        }))
    }

    /// `nqp::box_{i,n,s,u}` into a user class inheriting the matching native
    /// scalar (`class ValueObjAt is Str`, `class MyInt is Int`): MoarVM
    /// allocates the subclass with the value in its P6int/P6num/P6str body,
    /// which in mutsu is the payload attribute `.new` seeds
    /// (`runtime::seed_native_subclass_payloads`). The type operand may be
    /// the class or an instance of it. `None` for any other operand, or when
    /// the class inherits a different scalar than the value's.
    // Cost: O(1) for a built-in or unregistered type operand; else O(d + a),
    // d = MRO length (cached), a = attributes of the class (one `nqp::create`).
    fn box_into_scalar_subclass(
        &mut self,
        ty: &Value,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let class = match ty.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return None,
        };
        // `ObjAt` / `ValueObjAt` are core `is Str` classes mutsu builds
        // natively, around their `WHICH` string (`ValueMap.WHICH` boxes into
        // `ValueObjAt`).
        if crate::sym_in!(class, "ObjAt" | "ValueObjAt") {
            return matches!(value.view(), ValueView::Str(_))
                .then(|| crate::runtime::methods_object_native_ctors_misc::build_native_objat_value(class, std::slice::from_ref(value)));
        }
        let payload_key = match (
            self.types.native_scalar_backing_parent(class.as_str())?,
            value.view(),
        ) {
            ("Int", ValueView::Int(_) | ValueView::BigInt(_)) => INT_PAYLOAD,
            ("Num", ValueView::Num(_)) => NUM_PAYLOAD,
            ("Str", ValueView::Str(_)) => STR_PAYLOAD,
            // MoarVM's P6opaque boxes only the native its parent scalar holds.
            ("Int" | "Num" | "Str", _) => {
                let native = match value.view() {
                    ValueView::Int(_) | ValueView::BigInt(_) => "integer",
                    ValueView::Num(_) => "number",
                    _ => "string",
                };
                return Some(Err(RuntimeError::new(format!(
                    "This type cannot box a native {native}: P6opaque, {}",
                    crate::value::user_facing_type_name(class.as_str())
                ))));
            }
            _ => return None,
        };
        Some(self.nqp_create(Value::package(class)).inspect(|object| {
            if let ValueView::Instance { attributes, .. } = object.view() {
                attributes.insert(payload_key, value.clone());
            }
        }))
    }

    /// What `nqp::unbox_*` reads out of `obj` when it boxes a native value of
    /// its own: its `is box_target` attribute's value, the string a CStr
    /// object holds (`Nil` for a NULL one), or the payload of a user subclass
    /// of `Int`/`Num`/`Str`. `None` for any other value.
    // Cost: O(1) for a value that is not an object; else O(m + r) like
    // `box_target_attr_name`, plus O(n) to decode a C string of n bytes.
    pub(crate) fn unbox_native_through(&mut self, obj: &Value) -> Option<Value> {
        if let Some(inner) = crate::runtime::boot_scalar::unbox_boot_scalar(obj) {
            return Some(inner);
        }
        if !matches!(obj.view(), ValueView::Instance { .. } | ValueView::Mixin(..)) {
            return None;
        }
        self.unbox_declared_storage(obj)
            .or_else(|| scalar_subclass_payload(obj))
    }

    /// The `is box_target` attribute's value or the CStr string of `obj`.
    // Cost: O(1) while no `is box_target` attribute or `CStr` class is declared;
    // else as `unbox_native_through`.
    fn unbox_declared_storage(&mut self, obj: &Value) -> Option<Value> {
        {
            let reg = self.types.registry();
            if reg.cstr_classes.is_empty() && reg.box_target_attrs.is_empty() {
                return None;
            }
        }
        if let Some(text) = self.types.cstr_object_string(obj) {
            return Some(text);
        }
        let attr = self.box_target_attr_name(obj)?;
        crate::runtime::nqp_ops_builtin::nqp_attr_value(obj, &attr)
            .map(|v| crate::runtime::types::unwrap_varref_value(v).deref_container())
    }

}

/// The payload `box_into_scalar_subclass` (or the class's `.new`) put in
/// an instance of a user subclass of `Int`/`Num`/`Str`.
// Cost: O(1), at most four attribute-map probes.
pub(super) fn scalar_subclass_payload(obj: &Value) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = obj.view() else {
        return None;
    };
    numeric_payload_of(&attributes).or_else(|| attributes.as_map().get(STR_PAYLOAD).cloned())
}

/// The string a `str` location stores for `val`: a `Str`, an allomorph or an
/// instance of a `Str` subclass.
// Cost: O(1), plus the copy of an allomorph's string.
fn native_str_operand(val: &Value) -> Result<Value, RuntimeError> {
    if matches!(val.view(), ValueView::Str(_)) {
        return Ok(val.clone());
    }
    if let Some(payload) = scalar_subclass_payload(val)
        && matches!(payload.view(), ValueView::Str(_))
    {
        return Ok(payload);
    }
    if let ValueView::Enum {
        value: crate::value::EnumValue::Str(text),
        ..
    } = val.view()
    {
        return Ok(Value::str(text.to_string()));
    }
    // A `.WHICH` answer is boxed over its string.
    if let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = val.view()
        && attributes.as_map().is_objat_instance(class_name.as_str())
    {
        return Ok(Value::str(val.to_string_value()));
    }
    if let ValueView::Mixin(inner, mixins) = val.view() {
        match mixins.get("Str") {
            Some(text) => return Ok(Value::str(text.to_string_value())),
            None => return native_str_operand(inner),
        }
    }
    Err(RuntimeError::new(format!(
        "This type cannot unbox to a native string: P6opaque, {}",
        crate::value::type_name::unbox_debug_name(val)
    )))
}

/// The type that a value of the native type `name` boxes to. `None` for any
/// other type.
// Cost: O(1).
pub(crate) fn boxed_type_name(name: &str) -> Option<&'static str> {
    native_unbox_target(name).map(|what| match what {
        "a num" => "Num",
        "a str" => "Str",
        _ => "Int",
    })
}

/// Whether a routine of return type `declared` answers an unboxed value.
// Cost: O(1).
pub(crate) fn is_native_return_type(declared: &str) -> bool {
    native_unbox_target(declared).is_some()
}

/// What a routine whose return type is the native type `declared` answers for
/// `val`, which passed the return check: the unboxed number or string
/// (`sub f(--> int) { True }` answers `1`), or the refusal of an integer that
/// no machine integer holds. The width of the type does not matter
/// (`--> int8` answers `300`). `None` when `val` is answered as it is:
/// `declared` is no plain native type (`int:D` checks and keeps the value), or
/// `val` is already unboxed, `Nil` or a `Failure`.
// Cost: O(1).
#[inline]
fn native_return_value(
    declared: &str,
    val: &Value,
) -> Option<Result<Value, RuntimeError>> {
    if matches!(
        val.view(),
        ValueView::Int(_) | ValueView::Num(_) | ValueView::Str(_) | ValueView::Nil
    ) {
        return None;
    }
    let what = native_unbox_target(declared)?;
    unboxed_return_value(what, val)
}

/// The out-of-line rest of [`native_return_value`]; `what` is the kind of slot.
// Cost: O(1); O(d) for a BigInt, d = its digits.
#[inline(never)]
fn unboxed_return_value(what: &str, val: &Value) -> Option<Result<Value, RuntimeError>> {
    match val.view() {
        ValueView::Int(_) | ValueView::Num(_) | ValueView::Str(_) | ValueView::Nil => None,
        ValueView::ContainerRef(_) | ValueView::Scalar(_) => {
            let held = val.deref_container().into_descalarized();
            unboxed_return_value(what, &held).or(Some(Ok(held)))
        }
        // `<3>` answered by `--> str` keeps its number.
        ValueView::Mixin(_, mixins) if what == "a str" && mixins.contains_key("Str") => None,
        ValueView::Mixin(inner, _) => {
            unboxed_return_value(what, inner).or_else(|| Some(Ok((**inner).clone())))
        }
        ValueView::Instance { class_name, .. }
            if crate::value::failure_class::is_failure_class(class_name) =>
        {
            None
        }
        _ if is_null_string(what, val) => None,
        _ => Some(match what {
            "a num" => super::nqp_native_operand::nqp_native_num_operand(val),
            "a str" => native_str_operand(val),
            "an unsigned int" => super::nqp_native_operand::nqp_native_uint_operand(val),
            _ => super::nqp_native_operand::nqp_native_int_operand(val),
        }),
    }
}

/// Whether `held`, the value of a box target, is what a slot of the kind
/// `what` (see [`native_unbox_target`]) unboxes.
// Cost: O(1).
fn boxes_kind(held: &Value, what: &str) -> bool {
    match held.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => what.ends_with("int"),
        ValueView::Num(_) => what == "a num",
        ValueView::Str(_) => what == "a str",
        _ => false,
    }
}

impl Interpreter {
    /// The number or string in the `is box_target` attribute of the object
    /// `val`, which a routine with the native return type `declared` answers
    /// for it. `None` when `declared` is no plain native type or `val` boxes
    /// no value of its kind.
    // Cost: O(1) for a value that is no object or while neither a `CPointer`
    // class nor an `is box_target` attribute exists; else see
    // `cpointer_class_name` and `box_target_attr_name`.
    pub(crate) fn box_target_returned(&mut self, declared: &str, val: &Value) -> Option<Value> {
        if !matches!(val.view(), ValueView::Instance { .. }) {
            return None;
        }
        let what = native_unbox_target(declared)?;
        // An object of a `CPointer` class unboxes to the address it holds.
        if what.ends_with("int")
            && let ValueView::Instance { class_name, .. } = val.view()
            && self.cpointer_class_name(class_name.as_str()).is_some()
        {
            let address = crate::runtime::nativecall::value_c_address(val);
            return Some(Value::int(address as i64));
        }
        let attr = self.box_target_attr_name(val)?;
        let held = crate::runtime::nqp_ops_builtin::nqp_attr_value(val, &attr)
            .map(|v| crate::runtime::types::unwrap_varref_value(v).deref_container())?;
        boxes_kind(&held, what).then_some(held)
    }

    /// [`native_return_value`], and the boxed value of an object with a box
    /// target.
    // Cost: as `native_return_value`, plus `box_target_returned` for an object.
    #[inline]
    pub(crate) fn native_return(
        &mut self,
        declared: &str,
        val: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(held) = self.box_target_returned(declared, val) {
            return Some(Ok(held));
        }
        native_return_value(declared, val)
    }
}

impl crate::runtime::type_state::TypeState {
    /// The native value that the object `val` boxes, for a slot of the native
    /// type `constraint`: what its `is box_target` attribute holds, or the
    /// address of a `Pointer` or another object of the CPointer REPR (#25140).
    /// `None` when `constraint` is no native type, or `val` boxes no value of
    /// its kind.
    // Cost: O(1) for a value that is no object or a type that is not native;
    // else O(m + r), m = classes in the MRO, r = roles they compose.
    #[inline]
    pub(crate) fn native_value_in_object(
        &mut self,
        constraint: &str,
        val: &Value,
    ) -> Option<Value> {
        match val.view() {
            ValueView::Instance { .. } => self.native_value_in_instance(constraint, val),
            ValueView::Mixin(..) => self.native_value_in_mixin(constraint, val),
            _ => None,
        }
    }

    /// The number or string of `<3>` or `3 but Role`, for a slot of the native
    /// type `constraint`.
    // Cost: O(1), plus one subset probe for a native constraint.
    #[inline(never)]
    fn native_value_in_mixin(&mut self, constraint: &str, val: &Value) -> Option<Value> {
        let (base, _) = crate::runtime::types::strip_type_smiley(constraint);
        let what = native_unbox_target(base)?;
        if self.constraint_is_user_subset(base) {
            return None;
        }
        if what == "a str" {
            return native_str_operand(val)
                .ok()
                .filter(|held| matches!(held.view(), ValueView::Str(_)));
        }
        let ValueView::Mixin(inner, _) = val.view() else {
            return None;
        };
        boxes_kind(inner, what).then(|| Value::clone(inner))
    }

    /// The out-of-line rest of [`Self::native_value_in_object`].
    // Cost: see there.
    #[inline(never)]
    fn native_value_in_instance(&mut self, constraint: &str, val: &Value) -> Option<Value> {
        let ValueView::Instance { class_name, .. } = val.view() else {
            return None;
        };
        let (base, _) = crate::runtime::types::strip_type_smiley(constraint);
        let what = native_unbox_target(base)
            .or_else(|| self.native_int_binding_type(base).and_then(native_unbox_target))?;
        if self.constraint_is_user_subset(base) {
            return None;
        }
        if let Some(attr) = self.box_target_attr_of_class(class_name.as_str()) {
            let held = crate::runtime::nqp_ops_builtin::nqp_attr_value(val, &attr)
                .map(|v| crate::runtime::types::unwrap_varref_value(v).deref_container())?;
            return boxes_kind(&held, what).then_some(held);
        }
        (what.ends_with("int") && self.is_cpointer_repr_class(class_name))
            .then(|| Value::int(crate::runtime::nativecall::value_c_address(val) as i64))
    }

    /// Whether objects of `class` have the CPointer REPR: NativeCall's
    /// `Pointer`, a class declared `is repr('CPointer')`, or a subclass.
    // Cost: O(m), m = classes in the MRO.
    fn is_cpointer_repr_class(&self, class: Symbol) -> bool {
        let is_cpointer = |class: Symbol| {
            crate::qualified::last_segment(class) == crate::sym!("Pointer")
                || self.registry().cpointer_classes.contains(class.as_str())
        };
        is_cpointer(class) || self.class_mro(class.as_str()).iter().any(|c| is_cpointer(*c))
    }

    /// The refusal a store of `val` into a native scalar of `constraint` gets
    /// when `val` is `Nil` or a type object, which a native slot cannot hold
    /// (`my int $x = 1; $x = Nil` dies "Cannot unbox a type object (Nil) to
    /// int."). `None` for any other value, or a constraint that is no native
    /// type or that a user subset of the same name shadows (#12359, #21396).
    // Cost: O(1), plus one subset probe for a native constraint.
    pub(crate) fn native_store_unbox_refusal(
        &mut self,
        constraint: &str,
        val: &Value,
    ) -> Option<RuntimeError> {
        if !matches!(val.view(), ValueView::Nil | ValueView::Package(_)) {
            return None;
        }
        let what = native_unbox_target(constraint)?;
        if is_null_string(what, val) || self.constraint_is_user_subset(constraint) {
            return None;
        }
        unbox_type_object_error(val, what)
    }

    /// What a native scalar of type `constraint` holds once `val` is stored:
    /// the unboxed value, wrapped or truncated to the type's width, or
    /// rakudo's refusal of a value that does not unbox to it. `None` when
    /// `constraint` is no native type, or a user subset shadows it.
    // Cost: O(1), plus one subset probe for a native constraint.
    pub(crate) fn native_store_value(
        &mut self,
        constraint: &str,
        val: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let (base, _) = crate::runtime::types::strip_type_smiley(constraint);
        let what = native_unbox_target(base)?;
        if self.constraint_is_user_subset(base) {
            return None;
        }
        // What a routine returned may still be in its container.
        let held;
        let val = match val.view() {
            ValueView::ContainerRef(_) | ValueView::Scalar(_) | ValueView::VarRef { .. } => {
                held = val.unwrap_varref().deref_container().into_descalarized();
                &held
            }
            _ => val,
        };
        if is_null_string(what, val) {
            return Some(Ok(val.clone()));
        }
        if let Some(refused) = unbox_type_object_error(val, what) {
            return Some(Err(refused));
        }
        let boxed;
        let val = match self.native_value_in_object(base, val) {
            Some(value) => {
                boxed = value;
                &boxed
            }
            None => val,
        };
        // `<3>` and `3 but Role` keep the number inside.
        if what != "a str"
            && let ValueView::Mixin(inner, _) = val.view()
            && (what == "a num") == matches!(inner.view(), ValueView::Num(_))
        {
            return self.native_store_value(base, inner);
        }
        let unboxed = match what {
            "a num" => super::nqp_native_operand::nqp_native_num_operand(val),
            "a str" => native_str_operand(val),
            // The width decides how much of a big integer fits.
            _ if matches!(val.view(), ValueView::BigInt(_)) => Ok(val.clone()),
            "an unsigned int" => super::nqp_native_operand::nqp_native_uint_operand(val),
            _ => super::nqp_native_operand::nqp_native_int_operand(val),
        };
        Some(unboxed.and_then(|v| Interpreter::wrap_native_int_by_constraint(base, v)))
    }
}
