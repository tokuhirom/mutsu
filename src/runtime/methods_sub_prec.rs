//! `Routine.prec`: an operator routine's precedence hash (see
//! [`crate::op_prec`]).

use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;

/// Which of `Code`'s precedence rows a row selected (ADR-11276 §9.218): the
/// row passes it, so the bodies for a `&name` handle and a `Sub` do not read
/// the method name again.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum PrecQuery {
    /// `.prec`: the precedence hash.
    Prec,
    /// `.precedence`: the hash's `prec` entry as a `Str`.
    Precedence,
    /// `.associative`: the hash's `assoc` entry as a `Str`.
    Associative,
    /// `.is-implementation-detail`.
    ImplementationDetail,
    /// `.category`: the operator category of the routine's name.
    Category,
    /// `.properties`: the hash as an `OperatorProperties`.
    Properties,
    /// `.thunky`: the hash's `thunky` entry as a `Str`.
    Thunky,
    /// `.iffy`: whether the hash has an `iffy` entry.
    Iffy,
    /// `.reducer`: the `METAOP_REDUCE_*` routine `[op]` reduces a list with.
    Reducer,
}

impl PrecQuery {
    /// The method's name, for the code-object kinds that re-dispatch by name.
    // Cost: O(1).
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Prec => "prec",
            Self::Precedence => "precedence",
            Self::Associative => "associative",
            Self::ImplementationDetail => "is-implementation-detail",
            Self::Category => "category",
            Self::Properties => "properties",
            Self::Thunky => "thunky",
            Self::Iffy => "iffy",
            Self::Reducer => "reducer",
        }
    }
}

impl Interpreter {
    /// `&infix:<+>.prec`: the hash a trait on the routine `package::name`
    /// declared, else the built-in operator's, else its category's default.
    /// A routine that is not an operator answers an empty hash, as in Rakudo.
    // Cost: O(c + k), c = candidates registered under the name, k = entries.
    pub(super) fn routine_prec(
        &mut self,
        package: Symbol,
        name: Symbol,
        cell: Option<&crate::value::RoutineCell>,
    ) -> Value {
        let declared = self.declared_op_prec(package, name, cell);
        let prec = declared.or_else(|| {
            crate::op_prec::for_name(name.as_str()).map(crate::op_prec::OpPrec::from_entries)
        });
        let mut map = ValueMap::default();
        for (key, value) in prec.iter().flat_map(|prec| prec.entries()) {
            let value = if crate::op_prec::is_int_key(key) {
                Value::int(value.parse().unwrap_or(1))
            } else {
                Value::str(value.to_string())
            };
            map.insert(key.to_string(), value);
        }
        Value::hash(map)
    }

    /// `&infix:<+>.precedence` / `.associative`: the `prec` / `assoc` entry of
    /// [`Self::routine_prec`] as a `Str`, the empty string when the routine
    /// is not an operator (as in Rakudo).
    // Cost: O(c + k), c = candidates registered under the name, k = entries.
    pub(super) fn routine_prec_field(
        &mut self,
        package: Symbol,
        name: Symbol,
        cell: Option<&crate::value::RoutineCell>,
        field: &str,
    ) -> Value {
        let prec = self.declared_op_prec(package, name, cell).or_else(|| {
            crate::op_prec::for_name(name.as_str()).map(crate::op_prec::OpPrec::from_entries)
        });
        let found = prec
            .iter()
            .flat_map(|prec| prec.entries())
            .find(|(key, _)| *key == field)
            .map(|(_, value)| value.to_string());
        Value::str(found.unwrap_or_default())
    }

    /// `&infix:<+>.properties`: [`Self::routine_prec`] as an
    /// `OperatorProperties`; the class itself for a routine that is no
    /// operator (as in Rakudo).
    // Cost: O(c + k), c = candidates registered under the name, k = entries.
    pub(super) fn routine_properties(
        &mut self,
        package: Symbol,
        name: Symbol,
        cell: Option<&crate::value::RoutineCell>,
    ) -> Value {
        let prec = self.declared_op_prec(package, name, cell).or_else(|| {
            crate::op_prec::for_name(name.as_str()).map(crate::op_prec::OpPrec::from_entries)
        });
        prec.map_or_else(
            || Value::package(crate::sym!("OperatorProperties")),
            |prec| crate::rakuast_model::operator_props::of_precedence(&prec),
        )
    }

    /// `&infix:<+>.reducer`: the routine that reduces a list with an operator of
    /// this associativity; a routine that is no operator reduces from the left.
    /// `run_prelude_reducers` declares the routines in a unit that asks.
    // Cost: O(c + k), c = candidates registered under the name, k = entries.
    pub(super) fn routine_reducer(
        &mut self,
        package: Symbol,
        name: Symbol,
        cell: Option<&crate::value::RoutineCell>,
    ) -> Value {
        let prec = self.declared_op_prec(package, name, cell).or_else(|| {
            crate::op_prec::for_name(name.as_str()).map(crate::op_prec::OpPrec::from_entries)
        });
        let entry = |wanted: &str| {
            prec.iter()
                .flat_map(|prec| prec.entries())
                .find(|(key, _)| *key == wanted)
                .map_or("", |(_, value)| value)
        };
        self.resolve_code_var(crate::rakuast_model::operator_props::reducer_of(
            entry("assoc"),
            entry("dba"),
        ))
    }

    /// The `__prec` trait recorded on `package::name`, or on one of its
    /// `multi` candidates.
    pub(super) fn declared_op_prec(
        &mut self,
        package: Symbol,
        name: Symbol,
        cell: Option<&crate::value::RoutineCell>,
    ) -> Option<crate::op_prec::OpPrec> {
        // Only an operator's name takes a precedence; the routine
        // `.assuming` makes of an operator keeps the operator's cell.
        if crate::op_prec::routine_category(name.as_str()).is_empty() {
            return None;
        }
        // The value's own routine cell outlives the registry entry.
        if let Some(prec) = cell.and_then(|cell| cell.op_prec()) {
            return Some(prec.clone());
        }
        let key = crate::qualified::qualified(package, name);
        if let Some(prec) = self
            .types.routines()
            .functions
            .get(&key)
            .and_then(|def| def.op_prec.clone())
        {
            return Some(prec);
        }
        let keys = self.fn_keys_for_base(name.as_str());
        keys.iter().find_map(|key| {
            self.types.routines()
                .functions
                .get(key)
                .filter(|def| def.package == package && def.name == name)
                .and_then(|def| def.op_prec.clone())
        })
    }
}
