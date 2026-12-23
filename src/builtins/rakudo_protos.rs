//! The dispatchers of Rakudo's core routines: how many positionals a call of
//! `chars` or `index` can pass (#23218).
//!
//! mutsu implements its built-in routines in Rust, one arity at a time, so a
//! call no arity takes finds no implementation. What Rakudo says of it comes
//! from the routine's `proto`, whose signature `rakudo_protos.txt` records
//! (`scripts/gen-rakudo-protos.raku`).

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
// Cost: O(n log b), n = length of the name, b = bytes of the table (a binary
// search of its lines, which are sorted by name).
fn proto_row(name: &str) -> Option<&'static str> {
    let bytes = PROTOS.as_bytes();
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
        let (row_name, signature) = PROTOS[start..end].split_once('\t')?;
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
    let mut arity = ProtoArity {
        required: 0,
        most: Some(0),
    };
    for param in parameters(proto_row(name)?) {
        if param.starts_with("*%") || param.contains(" :") {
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
    Some(arity)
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_proto_row_is_found_by_its_name() {
        for line in PROTOS.lines() {
            let (name, signature) = line.split_once('\t').expect("two columns");
            assert_eq!(proto_row(name), Some(signature), "{name}");
        }
        assert_eq!(proto_row("no-such-routine"), None);
        assert_eq!(proto_row(""), None);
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
