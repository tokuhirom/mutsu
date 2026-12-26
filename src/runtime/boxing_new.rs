//! The `new` a class inherits from a built-in value or container type
//! (`class A is Int`, `class A is Array`).
//!
//! Rakudo's `Int.new`, `Array.new`, `Range.new` and their like allocate the
//! object (`nqp::create`) and fill in the value themselves; they never call
//! `bless`. So nothing of `BUILDALL` happens for such a class: its attributes
//! keep the empty state `CREATE` gives them, no initializer runs, a named
//! argument sets none, `is required` is not asked, and neither `BUILD` nor
//! `TWEAK` is called. A class that wants those calls `self.bless` itself.

use super::*;
use crate::builtins::native_base::{COMPLEX_PAYLOAD, INT_PAYLOAD, NUM_PAYLOAD, RAT_PAYLOAD};

impl crate::runtime::type_state::TypeState {
    /// The built-in type whose `new` the class `class` inherits when that
    /// `new` builds the object without `bless`; `None` for any other class.
    // Cost: O(m), m = the MRO's length.
    pub(crate) fn boxing_base(&mut self, class: &str) -> Option<&'static str> {
        let mro = self.class_mro(class);
        // An allomorph's value is a mixin, which its own constructor builds.
        if mro.contains(&crate::sym!("Allomorph")) {
            return None;
        }
        // A program's own `class Set` derives from no built-in one.
        mro.iter().filter(|c| c.as_str() != class).find_map(|c| {
            [
                "Int", "Num", "Rat", "FatRat", "Complex", "Hash", "Map", "Array", "List", "Set",
                "Bag", "Mix", "SetHash", "BagHash", "MixHash",
            ]
            .into_iter()
            .find(|base| *base == c.as_str())
        })
    }
}

impl Interpreter {
    /// An instance of `class` in the state `CREATE` leaves it in, holding the
    /// built-in value `payload` under `key`.
    // Cost: as `create_instance`.
    pub(crate) fn box_payload(&mut self, class: Symbol, key: &str, payload: Value) -> Value {
        let instance = self.create_instance(class);
        if let ValueView::Instance { attributes, .. } = instance.view() {
            attributes.insert(key, payload);
        }
        instance
    }

    /// `class.new(|args)` for a class whose inherited `new` is that of `base`
    /// ([`TypeState::boxing_base`]). `declared` is the registered class, which
    /// differs from `class` for a parameterized type.
    // Cost: O(k) for k arguments plus the constructor of `base`.
    pub(super) fn box_builtin_value(
        &mut self,
        class: Symbol,
        declared: Symbol,
        base: &'static str,
        type_args: Option<&[String]>,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let key = declared.as_str();
        // ADR-0054 S4: a `Slip` flattens into the slurpy of a container's
        // `new`, whatever the call site wrote.
        let positional = || {
            args.iter()
                .filter(|arg| !arg.is_string_pair_value())
                .flat_map(|arg| match arg.view() {
                    ValueView::Slip(items) => items.to_vec(),
                    _ => vec![arg.clone()],
                })
                .collect::<Vec<_>>()
        };
        let (slot, payload) = match base {
            "Int" | "Num" | "Rat" | "FatRat" | "Complex" => {
                if let Some(refused) = self.native_ctor_refusal(base, args) {
                    return Err(refused);
                }
                let built = self.dispatch_new(
                    Value::package(Symbol::intern(base)),
                    args.iter()
                        .filter(|arg| !arg.is_string_pair_value())
                        .cloned()
                        .collect(),
                )?;
                let slot = match base {
                    "Int" => INT_PAYLOAD,
                    "Num" => NUM_PAYLOAD,
                    "Complex" => COMPLEX_PAYLOAD,
                    _ => RAT_PAYLOAD,
                };
                (slot, Self::sink_failure_to_error(built)?)
            }
            // `A.new(:shape(2, 2), …)` stores what the shaped array takes.
            "Array"
                if args.iter().any(
                    |arg| matches!(arg.view(), ValueView::Pair(name, _) if name == "shape"),
                ) && self.parameterized_container_parent(key, "Array").is_none() =>
            {
                (
                    "__mutsu_array_storage",
                    self.dispatch_new(Value::package(Symbol::intern(base)), args.to_vec())?,
                )
            }
            "Array" | "List" => {
                let mut elems = positional();
                // `Array.new($seq)` iterates its one Seq, which consumes it.
                if let [only] = elems.as_mut_slice()
                    && !only.is_item_seq()
                    && base == "Array"
                {
                    *only = self.own_seq_for_store(only.clone(), '@')?;
                }
                let elems = self.types.positional_new_onearg_spread(key, elems);
                (
                    "__mutsu_array_storage",
                    self.positional_subclass_storage(key, elems)?,
                )
            }
            "Hash" | "Map" => {
                // Named arguments are entries only when nothing else is given.
                let has_positional = args.iter().any(|arg| !arg.is_string_pair_value());
                let entries = args
                    .iter()
                    .filter(|arg| !(has_positional && arg.is_string_pair_value()))
                    .cloned()
                    .collect();
                (
                    "__mutsu_hash_storage",
                    self.associative_subclass_storage(key, entries)?,
                )
            }
            _ => (
                "__baggy_data__",
                self.quanthash_base_storage(base, positional())?,
            ),
        };
        let mut instance = self.box_payload(declared, slot, payload);
        if class != declared
            && let ValueView::Instance { attributes, .. } = instance.view()
        {
            instance = Value::make_instance(class, attributes.to_map());
        }
        if let Some(type_args) = type_args
            && matches!(base, "Array" | "Hash")
        {
            instance = self.tag_container_metadata(
                instance,
                ContainerTypeInfo {
                    value_type: type_args
                        .first()
                        .cloned()
                        .unwrap_or_else(|| "Any".to_string()),
                    key_type: type_args.get(1).cloned().filter(|_| base == "Hash"),
                    declared_type: Some(class.resolve()),
                },
            );
        }
        Ok(instance)
    }
}
