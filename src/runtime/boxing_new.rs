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

    /// Whether `new` on the type object `class` is one of the constructors
    /// that allocate the object themselves: `class` is such a built-in type or
    /// inherits its `new`.
    // Cost: O(m), m = the MRO's length.
    fn new_allocates_itself(&mut self, class: &str) -> bool {
        let base = class.split_once('[').map_or(class, |(base, _)| base);
        (crate::sym_in!(
            Symbol::intern(base),
            "Int"
                | "Num"
                | "Rat"
                | "FatRat"
                | "Complex"
                | "Hash"
                | "Map"
                | "Array"
                | "List"
                | "Set"
                | "Bag"
                | "Mix"
                | "SetHash"
                | "BagHash"
                | "MixHash"
                | "Range"
                | "Pair"
                | "Seq"
                | "Slip"
                | "Version"
                | "Signature"
                | "Attribute"
                | "IntStr"
                | "NumStr"
                | "RatStr"
                | "ComplexStr"
        ) && !self.user_declared_classes.contains(base))
            || self.boxing_base(class).is_some()
    }
}

impl Interpreter {
    /// `instance`, which the `new` of `base` just built for the mixin type
    /// object `base but R`, with the roles composed onto it. Where that `new`
    /// allocates the object itself, the roles' attributes stay in the state
    /// `CREATE` gives them, like the class's own.
    // Cost: O(r) compositions, r = mixed-in roles, plus `new_allocates_itself`.
    pub(super) fn compose_roles_after_new(
        &mut self,
        base: &Value,
        instance: Value,
        mixins: &crate::value::MixinOverrides,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Package(class) = base.view()
            && self.types.new_allocates_itself(class.as_str())
        {
            return self.compose_mixin_type_roles_unbuilt(instance, mixins);
        }
        self.compose_mixin_type_roles(instance, mixins)
    }

    /// `callsame` from a user `new` called on the mixin type object
    /// `base but R`, when the next `new` is one that allocates the object
    /// itself; `None` for any other invocant.
    // Cost: O(1) for no such type object, else the construction.
    pub(super) fn mixin_new_base(
        &mut self,
        invocant: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Mixin(base, mixins) = invocant.view() else {
            return None;
        };
        let ValueView::Package(class) = base.view() else {
            return None;
        };
        if !self.types.new_allocates_itself(class.as_str()) {
            return None;
        }
        let built = self.mu_new_base(base.as_ref().clone(), args.to_vec())?;
        Some(built.and_then(|instance| self.compose_mixin_type_roles_unbuilt(instance, mixins)))
    }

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
    /// ([`boxing_base`](crate::runtime::type_state::TypeState::boxing_base)). `declared` is the registered class, which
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
                    return Err(super::methods_signature_errors::no_match_of_subclass(
                        refused, class, base, args,
                    ));
                }
                let built = self
                    .dispatch_new(Value::package(Symbol::intern(base)), positional())
                    .map_err(|err| {
                        super::methods_signature_errors::no_match_of_subclass(
                            err, class, base, args,
                        )
                    })?;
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

    /// `method` of an object that holds a number or a text, for the methods
    /// that hand the object on in a list
    /// ([`lists_the_instance`](crate::builtins::native_base::lists_the_instance))
    /// and, of an `is Str` class, those whose texts are objects of that class
    /// too ([`keeps_the_text_class`](crate::builtins::native_base::keeps_the_text_class)).
    /// `None` for any other receiver or method, and for one the class declares.
    // Cost: O(1) to decline; else the method's own cost, plus O(t), t = texts
    // it answers.
    pub(super) fn scalar_subclass_answer(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let payload = crate::value::numeric_payload::native_base_payload(target)?;
        let lists = crate::builtins::native_base::lists_the_instance(&payload, method);
        if !lists && !crate::builtins::native_base::keeps_the_text_class(&payload, method) {
            return None;
        }
        let class = target.plain_instance_class()?;
        if self
            .resolve_user_method_or_accessor(class.as_str(), method)
            .is_some()
        {
            return None;
        }
        if lists {
            // A class with elements of its own lists those.
            if ["list", "iterator"]
                .into_iter()
                .any(|own| self.has_user_method(class.as_str(), own))
            {
                return None;
            }
            let one = Value::array(vec![target.clone()]);
            if method == "list" {
                return Some(Ok(one));
            }
            return Some(self.call_method_with_values(one, method, args.to_vec()));
        }
        // The empty separator and one that keeps its matches make plain texts.
        let plain = method == "split"
            && (args.iter().any(Value::is_string_pair_value)
                || args
                    .first()
                    .is_some_and(|by| by.is_str_value() && by.to_string_value().is_empty()));
        let answer = match self.call_method_with_values(payload, method, args.to_vec()) {
            Ok(answer) if !plain => answer,
            other => return Some(other),
        };
        if matches!(method, "words" | "lines" | "comb" | "split") {
            if matches!(answer.view(), ValueView::Seq(_)) {
                let texts = crate::runtime::utils::value_to_list(&answer)
                    .into_iter()
                    .map(|text| self.box_text(class, text))
                    .collect();
                return Some(Ok(Value::seq(texts)));
            }
            return Some(Ok(answer));
        }
        Some(Ok(self.box_text(class, answer)))
    }

    /// `text` as an object of the `is Str` class `class`; a value that is no
    /// plain text as it is.
    // Cost: as `create_instance`.
    fn box_text(&mut self, class: Symbol, text: Value) -> Value {
        if text.is_str_value() {
            self.box_payload(class, crate::value::numeric_payload::STR_PAYLOAD, text)
        } else {
            text
        }
    }
}
