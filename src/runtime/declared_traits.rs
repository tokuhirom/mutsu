//! `.is-pure`, `.nodal`, `.is-hidden-from-backtrace` and `.DEPRECATED` of a
//! code object (#23411).
//!
//! In rakudo each of these core `is` traits mixes a role into the routine, and
//! only a routine that has the trait has the method. mutsu keeps the traits on
//! the routine's cell (`RoutineCell::declared_traits`) and the object's class
//! as it is; a routine without the trait has no such method here either. The
//! core routines that rakudo's setting marks are listed below.

use super::*;
use crate::value::FunctionDefHostExt;

/// Which core trait a row asks about.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum TraitQuery {
    Pure,
    Nodal,
    HiddenFromBacktrace,
    Deprecated,
}

impl TraitQuery {
    /// The answer of a routine declared with `traits`.
    // Cost: O(1), O(|message|) for `DEPRECATED`.
    fn read(self, traits: &crate::value::DeclaredTraits) -> Option<Value> {
        let written = match self {
            Self::Pure => traits.pure,
            Self::Nodal => traits.nodal,
            Self::HiddenFromBacktrace => traits.hidden_from_backtrace,
            Self::Deprecated => {
                return traits.deprecated.as_deref().map(|message| {
                    Value::str_from(if message.is_empty() {
                        "something else"
                    } else {
                        message
                    })
                });
            }
        };
        written.then_some(Value::TRUE)
    }
}

/// Whether `name` is the role of a core trait (`Interpreter::core_trait_roles`).
// Cost: O(1).
pub(crate) fn is_trait_role(name: &str) -> bool {
    matches!(
        name,
        "is-hidden-from-backtrace" | "is-DEPRECATED" | "is-nodal" | "is-pure"
    )
}

impl Interpreter {
    /// The names of the roles that the core traits of the code object `target`
    /// mix in, in a fixed order (rakudo: as written).
    // Cost: that of four `declared_trait_answer`s.
    pub(crate) fn core_trait_roles(&self, target: &Value) -> Vec<&'static str> {
        [
            (TraitQuery::HiddenFromBacktrace, "is-hidden-from-backtrace"),
            (TraitQuery::Deprecated, "is-DEPRECATED"),
            (TraitQuery::Nodal, "is-nodal"),
            (TraitQuery::Pure, "is-pure"),
        ]
        .into_iter()
        .filter(|(query, _)| self.declared_trait_answer(target, *query).is_some())
        .map(|(_, role)| role)
        .collect()
    }

    /// What the code object `target` answers for `query`; `None` when its
    /// routine does not have the trait, and so no such method.
    // Cost: O(log p) for a core routine or a dispatcher called like one, p = the
    // pure ones, plus a proto lookup for the dispatcher; O(1) otherwise.
    pub(crate) fn declared_trait_answer(&self, target: &Value, query: TraitQuery) -> Option<Value> {
        match target.view() {
            // `.assuming` answers a new routine, without the traits.
            ValueView::Sub(data)
                if !data.assumed_positional.is_empty() || !data.assumed_named.is_empty() =>
            {
                None
            }
            ValueView::Sub(data) => data
                .routine_cell
                .declared_traits()
                .and_then(|traits| query.read(traits))
                .or_else(|| {
                    // `multi infix:<+>` in the program: the dispatcher rakudo
                    // derives from the setting's proto, which is pure.
                    (query == TraitQuery::Pure
                        && data.env.contains_key("__mutsu_multi_dispatch_candidates")
                        && is_core_pure(data.name.as_str())
                        && self.resolve_proto_function_shared(data.name.as_str()).is_none())
                    .then_some(Value::TRUE)
                }),
            ValueView::Routine { name, package, .. } => {
                let key = crate::qualified::qualified(package, name);
                match self.types.routines().functions.get(&key) {
                    Some(def) => def
                        .routine_cell()
                        .declared_traits()
                        .and_then(|traits| query.read(traits)),
                    None => {
                        let name = name.as_str();
                        let marked = match query {
                            TraitQuery::Pure => is_core_pure(name),
                            TraitQuery::Nodal => {
                                name == "elems" || name.starts_with("postcircumfix:")
                            }
                            TraitQuery::HiddenFromBacktrace | TraitQuery::Deprecated => false,
                        };
                        marked.then_some(Value::TRUE)
                    }
                }
            }
            ValueView::Instance { attributes, .. } => {
                let attributes = attributes.as_map();
                if let Some(callable) = attributes.get(crate::sym!("__mutsu_method_callable"))
                    && let ValueView::Sub(data) = callable.view()
                    && let Some(traits) = data.routine_cell.declared_traits()
                {
                    return query.read(traits);
                }
                if query != TraitQuery::Nodal {
                    return None;
                }
                let name = attributes.get(crate::sym!("name"))?.to_string_value();
                let owner = attributes.get(crate::sym!("package"))?;
                let ValueView::Package(owner) = owner.view() else {
                    return None;
                };
                let (_, methods) = NODAL.iter().find(|(class, _)| owner.as_str() == *class)?;
                methods.contains(&name.as_str()).then_some(Value::TRUE)
            }
            _ => None,
        }
    }
}

/// Whether the core routine `name` is `is pure`. An operator with an angle
/// bracket in its symbol is listed as rakudo names it, `infix:«<=»`; a routine
/// value may hold it as `infix:<<=>`.
// Cost: O(log p), p = the pure core routines.
fn is_core_pure(name: &str) -> bool {
    if PURE.binary_search(&name).is_ok() {
        return true;
    }
    name.split_once(":<")
        .and_then(|(category, rest)| Some((category, rest.strip_suffix('>')?)))
        .filter(|(_, symbol)| symbol.contains(['<', '>']))
        .is_some_and(|(category, symbol)| {
            PURE.binary_search(&format!("{category}:«{symbol}»").as_str())
                .is_ok()
        })
}

/// The `is pure` routines of rakudo's setting, in byte order.
static PURE: &[&str] = &[
    "abs",
    "acos",
    "acosec",
    "acosech",
    "acosh",
    "acotan",
    "acotanh",
    "all",
    "any",
    "asec",
    "asech",
    "asin",
    "asinh",
    "atan",
    "atanh",
    "bag",
    "ceiling",
    "chars",
    "chr",
    "chrs",
    "cos",
    "cosec",
    "cosech",
    "cosh",
    "cotan",
    "cotanh",
    "cross",
    "defined",
    "exp",
    "expmod",
    "floor",
    "infix:<!=>",
    "infix:<%%>",
    "infix:<%>",
    "infix:<&>",
    "infix:<(&)>",
    "infix:<(+)>",
    "infix:<(-)>",
    "infix:<(.)>",
    "infix:<(==)>",
    "infix:<(^)>",
    "infix:<(cont)>",
    "infix:<(elem)>",
    "infix:<(|)>",
    "infix:<**>",
    "infix:<*>",
    "infix:<+&>",
    "infix:<+>",
    "infix:<+^>",
    "infix:<+|>",
    "infix:<,>",
    "infix:<->",
    "infix:<..>",
    "infix:<..^>",
    "infix:</>",
    "infix:<=:=>",
    "infix:<===>",
    "infix:<==>",
    "infix:<?&>",
    "infix:<?^>",
    "infix:<?|>",
    "infix:<X>",
    "infix:<Z>",
    "infix:<^..>",
    "infix:<^..^>",
    "infix:<^>",
    "infix:<after>",
    "infix:<before>",
    "infix:<but>",
    "infix:<cmp>",
    "infix:<div>",
    "infix:<eq>",
    "infix:<eqv>",
    "infix:<gcd>",
    "infix:<ge>",
    "infix:<gt>",
    "infix:<lcm>",
    "infix:<le>",
    "infix:<leg>",
    "infix:<lt>",
    "infix:<max>",
    "infix:<min>",
    "infix:<minmax>",
    "infix:<mod>",
    "infix:<ne>",
    "infix:<unicmp>",
    "infix:<x>",
    "infix:<|>",
    "infix:<~&>",
    "infix:<~>",
    "infix:<~^>",
    "infix:<~|>",
    "infix:<×>",
    "infix:<÷>",
    "infix:<⇒>",
    "infix:<∈>",
    "infix:<∉>",
    "infix:<∊>",
    "infix:<∋>",
    "infix:<∌>",
    "infix:<∍>",
    "infix:<−>",
    "infix:<∖>",
    "infix:<∩>",
    "infix:<∪>",
    "infix:<≠>",
    "infix:<≡>",
    "infix:<≢>",
    "infix:<≤>",
    "infix:<≥>",
    "infix:<≼>",
    "infix:<≽>",
    "infix:<⊂>",
    "infix:<⊃>",
    "infix:<⊄>",
    "infix:<⊅>",
    "infix:<⊆>",
    "infix:<⊇>",
    "infix:<⊈>",
    "infix:<⊉>",
    "infix:<⊍>",
    "infix:<⊎>",
    "infix:<⊖>",
    "infix:<⩵>",
    "infix:<⩶>",
    "infix:«(<)»",
    "infix:«(<+)»",
    "infix:«(<=)»",
    "infix:«(>)»",
    "infix:«(>+)»",
    "infix:«(>=)»",
    "infix:«+<»",
    "infix:«+>»",
    "infix:«<=>»",
    "infix:«<=»",
    "infix:«<»",
    "infix:«=>»",
    "infix:«>=»",
    "infix:«>»",
    "is-prime",
    "item",
    "log",
    "log10",
    "log2",
    "max",
    "min",
    "minmax",
    "mix",
    "none",
    "one",
    "ord",
    "ords",
    "pair",
    "postfix:<i>",
    "postfix:<ⁿ>",
    "prefix:<!>",
    "prefix:<+>",
    "prefix:<+^>",
    "prefix:<->",
    "prefix:<?>",
    "prefix:<?^>",
    "prefix:<^>",
    "prefix:<not>",
    "prefix:<so>",
    "prefix:<~>",
    "prefix:<~^>",
    "prefix:<−>",
    "roots",
    "round",
    "sec",
    "sech",
    "set",
    "sign",
    "sin",
    "sinh",
    "sqrt",
    "tan",
    "tanh",
    "unimatch",
    "uniname",
    "uninames",
    "uniprop",
    "uniprops",
    "unival",
    "univals",
    "wordcase",
    "zip",
];

/// The `is nodal` methods of rakudo's setting, by the class that declares them.
static NODAL: &[(&str, &[&str])] = &[
    ("Any", &["ASSIGN-KEY", "ASSIGN-POS", "AT-KEY", "AT-POS", "Array", "BIND-KEY", "Bag", "BagHash", "DELETE-KEY", "DELETE-POS", "EXISTS-KEY", "EXISTS-POS", "FLATTENABLE_HASH", "FLATTENABLE_LIST", "Hash", "List", "Map", "Mix", "MixHash", "Seq", "Set", "SetHash", "Slip", "Supply", "all", "antipairs", "any", "append", "batch", "categorize", "classify", "combinations", "deepmap", "duckmap", "eager", "elems", "end", "first", "flat", "flatmap", "grep", "hash", "head", "invert", "join", "keys", "kv", "list", "map", "max", "min", "minmax", "nodemap", "none", "one", "pairs", "pairup", "permutations", "pick", "prepend", "produce", "push", "reduce", "repeated", "reverse", "roll", "rotor", "serial", "slice", "sort", "splice", "squish", "sum", "tail", "tree", "unique", "unshift", "values"]),
    ("Array", &["ASSIGN-POS", "AT-POS", "DELETE-POS", "List", "Slip", "append", "flat", "pop", "prepend", "push", "reverse", "rotate", "shift", "splice", "tail", "unshift"]),
    ("Bag", &["ASSIGN-KEY", "AT-KEY", "Bag", "BagHash", "DELETE-KEY", "EXISTS-KEY", "Hash", "Mix", "MixHash", "Set", "SetHash", "antipairs", "deepmap", "elems", "hash", "invert", "keys", "kv", "list", "pairs", "pick", "values"]),
    ("BagHash", &["ASSIGN-KEY", "AT-KEY", "Bag", "BagHash", "DELETE-KEY", "EXISTS-KEY", "Hash", "Mix", "MixHash", "Set", "SetHash", "antipairs", "deepmap", "elems", "hash", "invert", "keys", "kv", "list", "pairs", "pick", "values"]),
    ("Hash", &["ASSIGN-KEY", "AT-KEY", "DELETE-KEY", "Hash", "Map"]),
    ("List", &["AT-POS", "Array", "Bag", "BagHash", "EXISTS-POS", "List", "Mix", "MixHash", "Set", "SetHash", "Slip", "Supply", "antipairs", "append", "combinations", "elems", "end", "flat", "head", "invert", "join", "keys", "kv", "list", "pairs", "permutations", "pick", "pop", "prepend", "push", "reverse", "roll", "rotate", "shift", "sort", "sum", "tail", "unshift", "values"]),
    ("Map", &["ASSIGN-KEY", "AT-KEY", "Bag", "BagHash", "EXISTS-KEY", "Hash", "Map", "Mix", "MixHash", "Set", "SetHash", "antipairs", "elems", "flat", "head", "invert", "keys", "kv", "list", "pairs", "pick", "roll", "sort", "values"]),
    ("Mix", &["ASSIGN-KEY", "AT-KEY", "Bag", "BagHash", "DELETE-KEY", "EXISTS-KEY", "Hash", "Mix", "MixHash", "Set", "SetHash", "antipairs", "deepmap", "elems", "hash", "invert", "keys", "kv", "list", "pairs", "pick", "values"]),
    ("MixHash", &["ASSIGN-KEY", "AT-KEY", "Bag", "BagHash", "DELETE-KEY", "EXISTS-KEY", "Hash", "Mix", "MixHash", "Set", "SetHash", "antipairs", "deepmap", "elems", "hash", "invert", "keys", "kv", "list", "pairs", "pick", "values"]),
    ("Pair", &["AT-KEY", "EXISTS-KEY", "antipairs", "invert", "keys", "kv", "pairs", "values"]),
    ("Range", &["AT-POS", "Bag", "BagHash", "EXISTS-POS", "Mix", "MixHash", "Set", "SetHash", "append", "elems", "list", "minmax", "pick", "pop", "prepend", "push", "shift", "sum", "unshift"]),
    ("Seq", &["AT-POS", "Array", "Bag", "BagHash", "EXISTS-POS", "List", "Mix", "MixHash", "Seq", "Set", "SetHash", "Slip", "eager", "elems", "flat", "head", "list", "reverse", "rotate", "slice", "sort"]),
    ("Set", &["ASSIGN-KEY", "AT-KEY", "Bag", "BagHash", "DELETE-KEY", "EXISTS-KEY", "Hash", "Mix", "MixHash", "Set", "SetHash", "antipairs", "deepmap", "elems", "hash", "keys", "kv", "list", "pairs", "pick", "values"]),
    ("SetHash", &["ASSIGN-KEY", "AT-KEY", "Bag", "BagHash", "DELETE-KEY", "EXISTS-KEY", "Hash", "Mix", "MixHash", "Set", "SetHash", "antipairs", "deepmap", "elems", "hash", "keys", "kv", "list", "pairs", "pick", "values"]),
    ("Slip", &["List", "Slip", "batch", "deepmap", "duckmap", "first", "grep", "head", "map", "nodemap", "pairup", "repeated", "rotor", "sort", "squish", "tail", "unique"]),
    ("Supply", &["Supply", "elems", "flat", "head", "list", "repeated", "rotor", "sort", "squish", "tail", "unique"]),
];
