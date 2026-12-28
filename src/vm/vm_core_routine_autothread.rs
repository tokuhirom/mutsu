//! Junction autothreading of a core routine called in its sub form (#18098).
//!
//! A built-in routine has no registered signature, so the by-name
//! autothreader (`maybe_autothread_func_call`) found no parameters to decide
//! with and declined: `abs(any(-1, -2))` reached the native function, which
//! does not take a Junction, and died with "Unknown function", while `uc` and
//! `sqrt` took the Junction as a plain value. Rakudo threads a Junction
//! argument whenever no candidate of the routine accepts it whole, and its
//! candidates are the snapshot in `builtins::rakudo_candidates`.
//!
//! A call through the routine's code object (`&sqrt(any(4, 9))`, `.map(&uc)`)
//! never reaches the by-name autothreader, so the two code-object call paths
//! (`vm_call_on_value_at`, `call_sub_value_container`) ask
//! `core_routine_value_threads` here, which decides by the same signatures
//! (#24227).

use super::vm_call_autothread::unwrap_junction_value;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{JunctionKind, Value};

/// Whether a Junction argument of the core routine `name` is threaded: the
/// routine has core candidates and none of them takes a Junction whole, that
/// is, none declares a `Mu` or `Junction` parameter, a positional slurpy
/// (`*@`, `**@`, `+@`, `+values`) or a capture (`|c`), each of which binds the
/// Junction as it is.
// Cost: O(c * s), c = core candidates of `name`, s = signature length; only
// reached for a call that has a Junction argument.
pub(super) fn core_routine_threads_junctions(name: &str) -> bool {
    let rows = crate::builtins::rakudo_candidates::core_sub_candidates(name);
    !rows.is_empty()
        && rows
            .iter()
            .all(|row| !signature_takes_junction(row.signature))
}

/// Whether a candidate signature, as Rakudo prints it (`:(Real:D $a)`), has a
/// parameter that binds a positional Junction without threading. A slurpy hash
/// (`*%_`) takes named arguments only.
// Cost: O(s), s = signature length.
fn signature_takes_junction(signature: &str) -> bool {
    let words = signature
        .split(|c: char| !(c.is_alphanumeric() || c == '_' || c == '-' || c == ':'))
        .filter(|word| !word.is_empty());
    let mut typed = false;
    for word in words {
        let base = word.split(':').next().unwrap_or(word);
        if matches!(base, "Mu" | "Junction") {
            typed = true;
        }
    }
    typed || signature.contains("*@") || signature.contains('+') || signature.contains('|')
}

/// Whether `name` is a built-in operator that threads a Junction operand. The
/// ones left out take it whole.
// Cost: O(n), n = length of `name`.
fn operator_threads_junctions(name: &str) -> bool {
    (name.starts_with("infix:<") || name.starts_with("prefix:<") || name.starts_with("postfix:<"))
        && name.ends_with('>')
        && !Interpreter::core_candidate_takes_junction(name)
        && !matches!(
            name,
            "infix:<,>"
                | "infix:<=>"
                | "infix:<=>>"
                | "infix:<and>"
                | "infix:<or>"
                | "infix:<not>"
                | "infix:<xor>"
                | "infix:<&&>"
                | "infix:<||>"
                | "infix:<^^>"
                | "infix:<//>"
                | "infix:<?&>"
                | "infix:<?|>"
                | "infix:<?^>"
                | "infix:<~~>"
                | "infix:<!~~>"
        )
}

impl Interpreter {
    /// The calls that a call of the core routine or operator value `name` with
    /// a positional Junction argument threads into: the kind of the resulting Junction and
    /// one argument list per eigenstate. `None` when the call is not threaded.
    /// The caller calls the same value again with each list, which threads over
    /// any further Junction. A routine the program declares itself threads by
    /// its own parameters, in the by-name call.
    // Cost: O(a) without a Junction argument (a = arguments), a tag probe each;
    // else O(c * s + e * a), c * s = the routine's core signatures, e =
    // eigenstates.
    pub(crate) fn core_routine_value_threads(
        &mut self,
        package: Symbol,
        name: Symbol,
        args: &[Value],
    ) -> Option<(JunctionKind, Vec<Vec<Value>>)> {
        let indices: Vec<usize> = args
            .iter()
            .enumerate()
            .filter(|(_, arg)| unwrap_junction_value(arg).is_some())
            .map(|(idx, _)| idx)
            .collect();
        if indices.is_empty() {
            return None;
        }
        let text = name.as_str();
        let threads = operator_threads_junctions(text)
            || (crate::qualified::is_global_package(package)
                && core_routine_threads_junctions(text)
                && !self.has_declared_function_cached(text)
                && !self.has_proto_cached(text)
                && !self.has_multi_candidates(text));
        if !threads {
            return None;
        }
        let idx = self.pick_autothread_junction_index(args, &indices);
        let (kind, values) = unwrap_junction_value(&args[idx])?;
        let calls = values
            .iter()
            .map(|eigenstate| {
                let mut threaded = args.to_vec();
                threaded[idx] = eigenstate.clone();
                threaded
            })
            .collect();
        Some((kind, calls))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn junction_taking_signatures() {
        assert!(signature_takes_junction(":(Mu $x)"));
        assert!(signature_takes_junction(":(Mu:D \\x)"));
        assert!(signature_takes_junction(":(Junction $j)"));
        assert!(signature_takes_junction(":(*@args)"));
        assert!(signature_takes_junction(":(**@args)"));
        assert!(signature_takes_junction(":(+@values)"));
        assert!(signature_takes_junction(":(|c)"));
        assert!(signature_takes_junction(":(&code, +values)"));
        assert!(!signature_takes_junction(":($what, *%_)"));
        assert!(!signature_takes_junction(":(Real:D $a)"));
        assert!(!signature_takes_junction(":(\\a)"));
        assert!(!signature_takes_junction(":(Int:D \\a --> Int:D)"));
        assert!(!signature_takes_junction(":($s --> Str:D)"));
    }

    #[test]
    fn operators() {
        assert!(operator_threads_junctions("infix:<+>"));
        assert!(operator_threads_junctions("prefix:<->"));
        assert!(!operator_threads_junctions("infix:<~~>"));
        assert!(!operator_threads_junctions("prefix:<!>"));
        assert!(!operator_threads_junctions("sqrt"));
    }

    #[test]
    fn core_routines() {
        assert!(core_routine_threads_junctions("abs"));
        assert!(core_routine_threads_junctions("chr"));
        assert!(!core_routine_threads_junctions("no-such-core-routine"));
    }
}
