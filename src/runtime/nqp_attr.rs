//! `nqp::getattr` / `nqp::bindattr` with the attribute name resolved where
//! the site is compiled (ADR-0121 D1/D3).
//!
//! The generic ops in `nqp_ops_builtin.rs` take the name as a `Value` and
//! re-derive everything from its text on every call: `string_value_cow`, the
//! twigil strip, a string-keyed attribute probe, and before any of that the
//! op-name `match` of the dispatch table. A site whose name operand is a
//! literal knows all of it up front. [`NqpAttrName`] carries it, and the two
//! entry points below answer a plain instance straight from its attribute
//! store; every other receiver (a List/Map's storage, a Match, a lazy
//! Match) takes the generic body with the name as written, so the two paths
//! cannot disagree.

use super::*;
pub(crate) use crate::opcode_sites::{
    NqpAttrCSite, NqpAttrConv, NqpAttrName, NqpAttrSite, NqpAttrSiteKind,
};


/// `NqpAttrName` methods kept beside their callers: `NqpAttrName` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait NqpAttrNameNqpAttrExt: Sized {
    fn new(name: &str) -> Self;
}

impl NqpAttrNameNqpAttrExt for NqpAttrName {
    // Cost: O(n), n = chars of the name; paid once per compiled site.
    fn new(name: &str) -> Self {
        let write = name
            .trim_start_matches(['$', '@', '%', '&'])
            .trim_start_matches(['!', '.']);
        Self {
            name: Symbol::intern(name),
            read_key: Symbol::intern(Interpreter::nqp_attr_bare(name)),
            write_key: (!write.is_empty()).then(|| Symbol::intern(write)),
            container_storage: matches!(write, "storage" | "reified" | "descriptor"),
            code_do: matches!(
                name,
                "$!do" | "$!signature" | "@!BUILDPLAN" | "@!BUILDALLPLAN"
            ),
        }
    }
}


/// `NqpAttrConv` methods kept beside their callers: `NqpAttrConv` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait NqpAttrConvNqpAttrExt: Sized {
    fn of_op(op: &str) -> Self;
    fn read(self, value: Option<Value>) -> Value;
    fn bind_op(self) -> &'static str;
    fn bind(self, raw: Value) -> Value;
}

impl NqpAttrConvNqpAttrExt for NqpAttrConv {
    /// The form of op `op` (`getattr_i`, `bindattr`, ...).
    fn of_op(op: &str) -> Self {
        if op.ends_with("_i") {
            Self::Int
        } else if op.ends_with("_n") {
            Self::Num
        } else if op.ends_with("_s") {
            Self::Str
        } else {
            Self::Obj
        }
    }

    /// What a read of this form hands back for the attribute value `value`
    /// (`None`: no such attribute): a native read answers its zero value.
    // Cost: O(1); the Str form adds O(n), n = chars of the value.
    fn read(self, value: Option<Value>) -> Value {
        match self {
            Self::Obj => value.unwrap_or(Value::NIL),
            Self::Int => Value::int(value.as_ref().map(to_int).unwrap_or(0)),
            Self::Num => Value::num(value.as_ref().map(|v| v.to_f64()).unwrap_or(0.0)),
            Self::Str => Value::str(
                value
                    .as_ref()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default(),
            ),
        }
    }

    /// The bind op of this form, as an error message names it.
    fn bind_op(self) -> &'static str {
        match self {
            Self::Obj => "bindattr",
            Self::Int => "bindattr_i",
            Self::Num => "bindattr_n",
            Self::Str => "bindattr_s",
        }
    }

    /// The value a bind of this form stores for operand `raw`: an nqp
    /// `int`/`num`/`str` attribute holds a native value, and code that reads
    /// it back with `getattr_i` expects one.
    // Cost: O(1); the Str form adds O(n), n = chars of the value.
    fn bind(self, raw: Value) -> Value {
        match self {
            Self::Obj => raw,
            Self::Int => Value::int(to_int(&raw)),
            Self::Num => Value::num(raw.to_f64()),
            Self::Str => Value::str(raw.to_string_value()),
        }
    }
}



/// `NqpAttrSite` methods kept beside their callers: `NqpAttrSite` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait NqpAttrSiteNqpAttrExt: Sized {
    fn of_op(op: &str, argc: usize, name: &str) -> Option<Self>;
    fn operands(self) -> usize;
    fn op_name(self) -> &'static str;
    fn run(self, obj: Value, val: Option<Value>) -> Result<Value, RuntimeError>;
}

impl NqpAttrSiteNqpAttrExt for NqpAttrSite {
    /// The site for op `op` called with `argc` operands whose third is the
    /// literal `name`. `None`: not an attribute op, or the operand count is
    /// not the op's, and the site keeps the generic dispatch.
    // Cost: O(n), n = chars of the name; paid once per compiled site.
    fn of_op(op: &str, argc: usize, name: &str) -> Option<Self> {
        // A Match's `$!made` is the match's `.made`, which only the generic op
        // (with the interpreter at hand) writes (#16888).
        if name == "$!made" {
            return None;
        }
        let kind = match (op, argc) {
            ("getattr" | "getattr_i" | "getattr_n" | "getattr_s", 3) => NqpAttrSiteKind::Get,
            ("bindattr" | "bindattr_i" | "bindattr_n" | "bindattr_s", 4) => NqpAttrSiteKind::Bind,
            ("p6bindattrinvres", 4) => NqpAttrSiteKind::BindInvres,
            _ => return None,
        };
        Some(Self {
            name: NqpAttrName::new(name),
            // `p6bindattrinvres` stores its value as given, like `bindattr`.
            conv: NqpAttrConv::of_op(op),
            kind,
        })
    }

    /// Operands the site leaves on the stack: the literal name is not one.
    fn operands(self) -> usize {
        match self.kind {
            NqpAttrSiteKind::Get => 2,
            NqpAttrSiteKind::Bind | NqpAttrSiteKind::BindInvres => 3,
        }
    }

    /// The op's name, as `use fatal` and error messages spell it.
    fn op_name(self) -> &'static str {
        match self.kind {
            NqpAttrSiteKind::Get => match self.conv {
                NqpAttrConv::Obj => "getattr",
                NqpAttrConv::Int => "getattr_i",
                NqpAttrConv::Num => "getattr_n",
                NqpAttrConv::Str => "getattr_s",
            },
            NqpAttrSiteKind::Bind => self.conv.bind_op(),
            NqpAttrSiteKind::BindInvres => "p6bindattrinvres",
        }
    }

    /// Run the site on its operands (the literal name excluded): the answer of
    /// the generic op for every receiver.
    // Cost: O(1) for a plain instance; other receivers cost what the generic op does.
    fn run(self, obj: Value, val: Option<Value>) -> Result<Value, RuntimeError> {
        match self.kind {
            NqpAttrSiteKind::Get => Ok(self
                .conv
                .read(Interpreter::nqp_getattr_named(&obj, self.name))),
            NqpAttrSiteKind::Bind => {
                let val = self.conv.bind(val.unwrap_or(Value::NIL));
                Interpreter::nqp_bindattr_named(self.op_name(), &obj, self.name, val.clone())?;
                Ok(val)
            }
            NqpAttrSiteKind::BindInvres => {
                let val = val.unwrap_or(Value::NIL);
                if self.name.container_storage
                    && let Some(adopted) =
                        Interpreter::adopt_raw_storage(&obj, self.name.name.as_str(), &val)
                {
                    return Ok(adopted);
                }
                if let Some(capture) =
                    Interpreter::capture_with_storage(&obj, self.name.name.as_str(), &val)
                {
                    return Ok(capture);
                }
                Interpreter::nqp_bindattr_named(self.op_name(), &obj, self.name, val)?;
                Ok(obj)
            }
        }
    }
}


/// `NqpAttrCSite` methods kept beside their callers: `NqpAttrCSite` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait NqpAttrCSiteNqpAttrExt: Sized {
    fn stack_operands(&self) -> usize;
}

impl NqpAttrCSiteNqpAttrExt for NqpAttrCSite {
    /// Operands on the stack when the op runs.
    fn stack_operands(&self) -> usize {
        self.site.operands() - usize::from(self.class.is_some())
    }
}

impl Interpreter {
    /// `nqp::getattr` (and the typed reads, which convert the result) with a
    /// pre-resolved name. Same answer as the generic op for every receiver.
    // Cost: O(1) for a plain instance, one hash probe of an interned id (two when the
    // operand's twigil form is also probed); other receivers cost what the generic op does.
    pub(crate) fn nqp_getattr_named(obj: &Value, name: NqpAttrName) -> Option<Value> {
        // A `Capture` subclass's `@!list` / `%!hash` (`capture_storage`).
        if crate::sym_in!(name.read_key, "hash" | "list")
            && let Some(storage) = Self::capture_storage_read(obj, name.read_key.as_str())
        {
            return storage;
        }
        // A plain instance only: a Match (lazy, a `Match` instance, or a
        // grammar cursor) has NQP-level attribute names that are not the keys
        // mutsu stores, so it takes the generic body.
        if !name.container_storage
            && !obj.is_lazy_match_value()
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = obj.view()
            && class_name != crate::sym!("Match")
        {
            let attrs = attributes.as_map();
            if !attrs.contains_key(crate::value::match_view::cursor_match_marker()) {
                let found = attrs
                    .get_vivify(name.read_key)
                    .or_else(|| {
                        if name.read_key == name.name {
                            None
                        } else {
                            attrs.get_vivify(name.name)
                        }
                    })
                    .cloned();
                // An attribute the instance does not store may still be a
                // view the generic body computes (`IO::Path`'s `$!os-path`).
                if found.is_some() || class_name != crate::sym!("IO::Path") {
                    return found;
                }
            }
        }
        Self::nqp_attr_value(obj, name.name.as_str())
    }

    /// `nqp::bindattr` with a pre-resolved name: the store of
    /// [`Self::nqp_bindattr_value`] for every receiver.
    // Cost: O(1) for a plain instance; other receivers cost what the generic op does.
    pub(crate) fn nqp_bindattr_named(
        op: &str,
        obj: &Value,
        name: NqpAttrName,
        val: Value,
    ) -> Result<(), RuntimeError> {
        if let Some(key) = name.write_key
            && crate::sym_in!(key, "hash" | "list")
            && Self::capture_storage_bind(obj, key.as_str(), &val)
        {
            return Ok(());
        }
        if let Some(key) = name.write_key
            && !name.container_storage
            && let ValueView::Instance { attributes, .. } = obj.view()
        {
            // A Proxy or a cell is the attribute's container, so it replaces
            // the slot (a bind); see `nqp_bindattr_value`.
            if Self::is_non_mirrorable_attr_value(&val) {
                attributes.bind_attr_replace(key, val);
            } else {
                attributes.bind_attr_through(key, val);
            }
            return Ok(());
        }
        Self::nqp_bindattr_value(op, obj, name.name.as_str(), val)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn attr_names_resolve_like_the_generic_ops() {
        let n = NqpAttrName::new("@!items");
        assert_eq!(n.read_key, Symbol::intern("items"));
        assert_eq!(n.write_key, Some(Symbol::intern("items")));
        // No twigil: the name is its own key.
        let n = NqpAttrName::new("plain");
        assert_eq!(n.read_key, n.name);
        // A name that strips to nothing has no key to bind.
        assert_eq!(NqpAttrName::new("$!").write_key, None);
        // A container's element store is answered by the generic body.
        assert!(NqpAttrName::new("$!storage").container_storage);
        assert!(NqpAttrName::new("$!reified").container_storage);
        assert!(!NqpAttrName::new("$!items").container_storage);
        // A public twigil is not stripped for a read (see `nqp_attr_bare`),
        // but is for a bind.
        let n = NqpAttrName::new("$.x");
        assert_eq!(n.read_key, Symbol::intern("$.x"));
        assert_eq!(n.write_key, Some(Symbol::intern("x")));
    }

    #[test]
    fn typed_forms_convert_like_the_generic_ops() {
        assert_eq!(NqpAttrConv::of_op("getattr_i"), NqpAttrConv::Int);
        assert_eq!(NqpAttrConv::of_op("bindattr_s"), NqpAttrConv::Str);
        assert_eq!(NqpAttrConv::of_op("getattr"), NqpAttrConv::Obj);
        assert_eq!(NqpAttrConv::Int.read(None).to_string_value(), "0");
        assert_eq!(NqpAttrConv::Num.read(None).to_f64(), 0.0);
        assert_eq!(NqpAttrConv::Str.read(None).to_string_value(), "");
        assert!(NqpAttrConv::Obj.read(None).is_nil());
        assert_eq!(
            NqpAttrConv::Int
                .bind(Value::str("7".to_string()))
                .to_string_value(),
            "7"
        );
        assert_eq!(NqpAttrConv::Str.bind_op(), "bindattr_s");
    }
}
