//! The dispatchers of Rakudo's core routines: how many positionals a call of
//! `chars` or `index` can pass (#23218).
//!
//! mutsu implements its built-in routines in Rust, one arity at a time, so a
//! call no arity takes finds no implementation. What Rakudo says of it comes
//! from the routine's `proto`, whose signature `rakudo_protos.txt` records
//! (`scripts/gen-rakudo-protos.raku`). The table has the operators and the
//! `only` routines too, so that `&chars.signature` is Rakudo's (#23758).

use crate::ast::{ParamDef, ParamTarget};

const PROTOS: &str = mutsu_core::rakudo_data::PROTOS;

/// The positionals a core routine's `proto` takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct ProtoArity {
    /// How many it requires.
    pub(crate) required: usize,
    /// How many it takes at most; `None` for any number (`|`).
    pub(crate) most: Option<usize>,
}

impl ProtoArity {
    // Cost: O(1).
    pub(crate) fn takes(&self, given: usize) -> bool {
        given >= self.required && self.most.is_none_or(|most| given <= most)
    }

    /// The binder's message for a call that passes `given` positionals, which
    /// this arity does not take.
    // Cost: O(1).
    pub(crate) fn mismatch_message(&self, given: usize) -> String {
        let few = given < self.required;
        let Some(most) = self.most else {
            return format!(
                "Too few positionals passed; expected at least {} arguments but got only {given}",
                self.required
            );
        };
        let expected = match (self.required, most) {
            (1, 1) => "1 argument".to_string(),
            (required, most) if required == most => format!("{most} arguments"),
            (required, most) if required + 1 == most => format!("{required} or {most} arguments"),
            (required, most) => format!("{required} to {most} arguments"),
        };
        format!(
            "Too {} positionals passed; expected {expected} but got {given}",
            if few { "few" } else { "many" }
        )
    }
}

/// The signature of the `proto` of the core routine `name`, as
/// `Signature.raku` prints it; `None` for an operator, an `only` routine and
/// any other name.
// Cost: as `signature_row`.
fn proto_row(name: &str) -> Option<&'static str> {
    if name.contains(':') {
        return None;
    }
    signature_row(name).filter(|row| !row.ends_with(ONLY))
}

/// What ends the row of a routine that has no `proto`.
const ONLY: &str = "\tonly";

/// The row of the core routine or operator `name`, without the name.
// Cost: O(n log b), n = length of the name, b = bytes of the table (a binary
// search of its lines, which are sorted by name).
fn signature_row(name: &str) -> Option<&'static str> {
    table_row(PROTOS, name)
}

/// The rest of the line of `table` that starts with `name` and a tab.
// Cost: O(n log b), n = length of the name, b = bytes of the table (a binary
// search of its lines, which are sorted by name).
fn table_row(table: &'static str, name: &str) -> Option<&'static str> {
    let bytes = table.as_bytes();
    let (mut from, mut to) = (0, bytes.len());
    while from < to {
        let middle = from + (to - from) / 2;
        let start = bytes[from..middle]
            .iter()
            .rposition(|&b| b == b'\n')
            .map_or(from, |at| from + at + 1);
        let end = bytes[middle..to]
            .iter()
            .position(|&b| b == b'\n')
            .map_or(to, |at| middle + at);
        let (row_name, signature) = table[start..end].split_once('\t')?;
        match row_name.cmp(name) {
            std::cmp::Ordering::Equal => return Some(signature),
            std::cmp::Ordering::Less => from = end + 1,
            std::cmp::Ordering::Greater => to = start,
        }
    }
    None
}

/// The parameters of a `proto_row` signature.
// Cost: O(s), s = length of the signature.
fn parameters(signature: &str) -> impl Iterator<Item = &str> {
    signature
        .strip_prefix(":(")
        .and_then(|s| s.strip_suffix(')'))
        .unwrap_or_default()
        .split(", ")
}

/// How many positionals the core routine `name` takes, by its `proto`.
// Cost: as `proto_row`, plus O(s), s = length of the signature.
pub(crate) fn proto_arity(name: &str) -> Option<ProtoArity> {
    Some(row_arity(proto_row(name)?))
}

/// How many positionals a call of the core routine `name` can pass, whether it
/// has a `proto` or is an `only` routine.
// Cost: as `proto_arity`.
pub(crate) fn routine_arity(name: &str) -> Option<ProtoArity> {
    let row = signature_row(name)?;
    Some(row_arity(row.strip_suffix(ONLY).unwrap_or(row)))
}

/// The signature of the core routine `name` when Rakudo's optimizer counts the
/// arguments of a call of it by its one candidate: it has no `proto`.
// Cost: as `signature_row` for the names listed here, else O(1).
pub(crate) fn only_signature(name: &str) -> Option<&'static str> {
    matches!(
        name,
        "callsame" | "nextsame" | "lastcall" | "nextcallee" | "emit" | "make" | "repl"
    )
    .then(|| signature_row(name)?.strip_suffix(ONLY)?.strip_prefix(':'))
    .flatten()
}

// Cost: O(s), s = length of the signature.
fn row_arity(row: &str) -> ProtoArity {
    let mut arity = ProtoArity {
        required: 0,
        most: Some(0),
    };
    for param in parameters(row) {
        // `:()` has no parameter, nor has `:( --> Nil)`.
        let param = param.split(" --> ").next().unwrap_or(param);
        if param.is_empty() || param.starts_with("*%") || param.contains(" :") {
            continue;
        }
        if param == "|" {
            arity.most = None;
            continue;
        }
        arity.most = arity.most.map(|most| most + 1);
        if !param.ends_with('?') {
            arity.required += 1;
        }
    }
    arity
}

/// The signature of the core routine `name`'s `proto` as rakudo's compile
/// errors print it: `($, *%)`, `(Mu, *%)`.
// Cost: as `proto_row`, plus O(s), s = length of the signature.
pub(crate) fn proto_signature(name: &str) -> Option<String> {
    let params: Vec<String> = parameters(proto_row(name)?)
        .map(|param| param.replace("Mu $", "Mu"))
        .collect();
    Some(format!("({})", params.join(", ")))
}

/// The first named argument of `keys` that no candidate of the core multi sub
/// `name` takes, with the candidates' signatures: what makes `uc("a", :x)` a
/// call Rakudo cannot resolve. `None` for a name that is no core multi sub.
// Cost: as `table_row`, plus O(k * s), k = keys, s = length of the signatures.
pub(crate) fn refused_named<'k>(
    name: &str,
    mut keys: impl Iterator<Item = &'k str>,
) -> Option<Vec<&'static str>> {
    let row = table_row(mutsu_core::rakudo_data::ROUTINE_CANDIDATES, name)?;
    keys.any(|key| !row.split('\t').any(|signature| takes_named(signature, key)))
        .then(|| row.split('\t').collect())
}

/// Whether a signature takes the named argument `key`: it has a parameter
/// `:$key` or `:key($var)`, or one that takes any (`|c`, `*%_`). A capture with
/// a signature of its own (`|cap (*@msg)`) takes what that one does.
// Cost: O(s), s = length of the signature.
pub(crate) fn takes_named(signature: &str, key: &str) -> bool {
    signature.split([' ', '(']).enumerate().any(|(at, word)| {
        let has_signature = || {
            signature
                .split([' ', '('])
                .nth(at + 1)
                .is_some_and(str::is_empty)
        };
        if word.starts_with('|') && !has_signature() || word.starts_with("*%") {
            return true;
        }
        let Some(name) = word.strip_prefix(':') else {
            return false;
        };
        let name = name.trim_start_matches(['$', '@', '%', '&']);
        name.strip_prefix(key).is_some_and(|rest| {
            !rest.starts_with(|c: char| c.is_alphanumeric() || matches!(c, '-' | '_' | '\''))
        })
    })
}

/// The parameters of the core routine or operator `name`, as the parser builds
/// them for `($, $?, *%)`. `None` for a name that is not Rakudo's and for the
/// few routines whose signature needs the parser (`EVAL`, `RUN-MAIN`).
// Cost: as `signature_row`, plus O(s), s = length of the signature.
pub(crate) fn core_param_defs(name: &str) -> Option<Vec<ParamDef>> {
    let row = signature_row(name).or_else(|| {
        // `infix:<<>` is how mutsu names what Rakudo calls `infix:«<»`.
        let (category, rest) = name.split_once(":<")?;
        signature_row(&format!("{category}:«{}»", rest.strip_suffix('>')?))
    })?;
    let signature = row.strip_suffix(ONLY).unwrap_or(row);
    let list = signature.strip_prefix(":(")?.strip_suffix(')')?;
    let list = list.split("-->").next()?.trim();
    if list.is_empty() {
        return Some(Vec::new());
    }
    list.split(", ").map(core_param_def).collect()
}

/// One parameter of [`core_param_defs`].
// Cost: O(|param|).
fn core_param_def(param: &str) -> Option<ParamDef> {
    let (type_constraint, variable) = match param.split_once(' ') {
        Some((constraint, variable)) => (Some(constraint.to_string()), variable),
        None => (None, param),
    };
    let anonymous = |name: &str, sigil| ParamDef {
        target: ParamTarget::Anonymous(sigil),
        ..ParamDef::blank(name.to_string())
    };
    let named = |name: &str| ParamDef::blank(name.to_string());
    let def = match variable {
        "$" => anonymous("__ANON_STATE#", '$'),
        "$?" => ParamDef {
            optional_marker: true,
            ..named("__ANON_OPTIONAL__")
        },
        "&?" => ParamDef {
            optional_marker: true,
            ..named("&")
        },
        "*%" => ParamDef {
            slurpy: true,
            ..anonymous("%__ANON_HASH__", '%')
        },
        "|" => ParamDef {
            slurpy: true,
            sigilless: true,
            ..named("_capture")
        },
        _ => {
            if let Some(name) = variable.strip_prefix('\\') {
                ParamDef {
                    sigilless: true,
                    ..named(name)
                }
            } else if let Some(name) = variable.strip_prefix('|') {
                ParamDef {
                    slurpy: true,
                    sigilless: true,
                    ..named(name)
                }
            } else {
                let name = variable.strip_prefix('*')?;
                ParamDef {
                    slurpy: true,
                    ..named(name)
                }
            }
        }
    };
    Some(ParamDef {
        type_constraint,
        ..def
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_proto_row_is_found_by_its_name() {
        for line in PROTOS.lines() {
            let (name, row) = line.split_once('\t').expect("two columns");
            assert_eq!(signature_row(name), Some(row), "{name}");
        }
        assert_eq!(proto_row("no-such-routine"), None);
        assert_eq!(proto_row(""), None);
        assert_eq!(proto_row("callwith"), None);
        assert_eq!(proto_row("infix:<+>"), None);
    }

    #[test]
    fn only_a_few_signatures_are_left_to_the_parser() {
        let left: Vec<&str> = PROTOS
            .lines()
            .filter_map(|line| line.split('\t').next())
            .filter(|name| core_param_defs(name).is_none())
            .collect();
        assert_eq!(
            left,
            ["DYNAMIC-FALLBACK", "EVAL", "NYI", "RUN-MAIN", "callframe"]
        );
    }

    #[test]
    fn named_arguments_no_candidate_takes_are_refused() {
        let refused = |name: &str, key: &str| refused_named(name, [key].into_iter()).is_some();
        assert!(refused("uc", "x"));
        assert!(refused("index", "ignore"));
        assert!(!refused("index", "i"));
        assert!(!refused("index", "ignorecase"));
        assert!(!refused("comb", "match"));
        assert!(!refused("say", "x"));
        assert!(!refused("no-such-routine", "x"));
    }

    #[test]
    fn arities_follow_the_signatures() {
        let arity = |required, most| Some(ProtoArity { required, most });
        assert_eq!(proto_arity("chars"), arity(1, Some(1)));
        assert_eq!(proto_arity("index"), arity(2, Some(3)));
        assert_eq!(proto_arity("sleep"), arity(0, Some(1)));
        assert_eq!(proto_arity("split"), arity(2, None));
        assert_eq!(proto_arity("say"), arity(0, None));
        assert_eq!(proto_arity("EVAL"), arity(1, Some(1)));
        assert_eq!(proto_signature("defined").as_deref(), Some("(Mu, *%)"));
    }
}
