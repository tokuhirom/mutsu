//! Narrowness of parameterized declared types in multi dispatch (#23085).
//!
//! The type-distance walk ranks a parameter by its bare type name, so
//! `Array[Int] $a` and `Array $a` are equally near an `Array[Int]` argument.
//! Rakudo orders two candidates by their declared types, and `Array[Int]` is a
//! subtype of `Array`; `R[Int]` is one of `R[Cool]` too.

use crate::symbol::Symbol;

/// The type arguments a constraint spells after its name, brackets included
/// (`[Int]` of `Array[Int]:D`), or `None` when it has none.
// Cost: O(n), n = bytes of `constraint`.
pub(super) fn type_arguments(constraint: &str) -> Option<&str> {
    let rest = &constraint[super::dispatch::constraint_base_name(constraint).len()..];
    if !rest.starts_with('[') {
        return None;
    }
    let mut depth = 0usize;
    for (i, b) in rest.bytes().enumerate() {
        match b {
            b'[' => depth += 1,
            b']' => {
                depth -= 1;
                if depth == 0 {
                    return Some(&rest[..=i]);
                }
            }
            _ => {}
        }
    }
    None
}

/// The arguments of `[A, B[C, D]]`, split at the top level.
// Cost: O(n), n = bytes of `bracketed`.
fn split_arguments(bracketed: &str) -> Vec<&str> {
    let inner = &bracketed[1..bracketed.len() - 1];
    let (mut depth, mut start) = (0usize, 0usize);
    let mut out = Vec::new();
    for (i, b) in inner.bytes().enumerate() {
        match b {
            b'[' => depth += 1,
            b']' => depth = depth.saturating_sub(1),
            b',' if depth == 0 => {
                out.push(inner[start..i].trim());
                start = i + 1;
            }
            _ => {}
        }
    }
    out.push(inner[start..].trim());
    out
}

/// Whether the declared type `sub` is the same as or narrower than `sup`, where
/// either may carry type arguments. `conforms` answers for bare names.
// Cost: O(n + a * r), n = bytes of both names, a = type arguments, r = the
// cost of one `conforms` call.
pub(super) fn declared_conforms(
    sub: Symbol,
    sup: Symbol,
    conforms: &dyn Fn(Symbol, Symbol) -> bool,
) -> bool {
    if sub == sup {
        return true;
    }
    let (sub_name, sup_name) = (sub.resolve(), sup.resolve());
    let (sub_args, sup_args) = (type_arguments(&sub_name), type_arguments(&sup_name));
    if sub_args.is_none() && sup_args.is_none() {
        return conforms(sub, sup);
    }
    let base = |name: &str| Symbol::intern(super::dispatch::constraint_base_name(name));
    let (sub_base, sup_base) = (base(&sub_name), base(&sup_name));
    if sub_base != sup_base && !conforms(sub_base, sup_base) {
        return false;
    }
    match (sub_args, sup_args) {
        // A type with arguments is a subtype of its bare name.
        (_, None) => true,
        // The bare name is the wider one. An untyped core container is no
        // `Positional[Int]` either, while a class may compose `R[Int]`.
        (None, Some(_)) => {
            sub_base != sup_base
                && !matches!(
                    sub_base.as_str(),
                    "Array" | "List" | "Seq" | "Hash" | "Map" | "Positional" | "Associative" | "Callable"
                )
        }
        (Some(a), Some(b)) => {
            let (a, b) = (split_arguments(a), split_arguments(b));
            a.len() >= b.len()
                && a.iter().zip(&b).all(|(x, y)| {
                    declared_conforms(Symbol::intern(x), Symbol::intern(y), conforms)
                })
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn type_arguments_are_the_balanced_bracket_after_the_name() {
        assert_eq!(type_arguments("Array[Int]:D"), Some("[Int]"));
        assert_eq!(type_arguments("Foo::Bar[A[B], C]"), Some("[A[B], C]"));
        assert_eq!(type_arguments("Array"), None);
        assert_eq!(split_arguments("[A[B, D], C]"), vec!["A[B, D]", "C"]);
    }

    #[test]
    fn arguments_narrow_a_type() {
        let conforms = |a: Symbol, b: Symbol| {
            a == b || matches!((a.as_str(), b.as_str()), ("Int", "Cool") | ("Array", "Positional"))
        };
        let ok = |a: &str, b: &str| {
            declared_conforms(Symbol::intern(a), Symbol::intern(b), &conforms)
        };
        assert!(ok("Array[Int]", "Array") && !ok("Array", "Array[Int]"));
        assert!(ok("R[Int]", "R[Cool]") && !ok("R[Cool]", "R[Int]"));
        assert!(ok("Array[Int]", "Positional[Cool]") && !ok("Array", "Positional[Int]"));
        assert!(!ok("Array[Int]", "Hash"));
    }
}
