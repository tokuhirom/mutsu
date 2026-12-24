//! A symbolic name (`$::($name)`, `@::($name)`) that no variable has (#23488).
//!
//! Reading one answers a `Failure` of `X::NoSuchSymbol`, so `//` can try the
//! next spelling and any other use throws. Storing to one throws: a symbolic
//! name finds a variable, it does not declare one.

use super::vm_misc_codevar::sigiled_name;
use super::*;

/// What rakudo reports as the missing symbol: the part of a qualified name
/// below its first package, with the sigil on the last component (`A::B::x` is
/// `B::$x`), and nothing for a simple name.
// Cost: O(|name|).
fn missing_symbol(sigil: &str, name: &str) -> String {
    let segments = crate::qualified::segments(Symbol::intern(name));
    let Some((last, path)) = segments.get(1..).and_then(<[Symbol]>::split_last) else {
        return String::new();
    };
    let mut symbol = String::new();
    for package in path {
        symbol.push_str(package.as_str());
        symbol.push_str("::");
    }
    symbol + sigil + last.as_str()
}

impl Interpreter {
    /// What reading the name `sigil::(name)` answers when no variable was
    /// found: a variable every scope has that is not set yet, or the failure.
    // Cost: O(l + |name|), l = the slots of the running code.
    pub(super) fn symbolic_name_miss(&self, code: &CompiledCode, sigil: &str, name: &str) -> Value {
        match (sigil, name) {
            ("$", "/" | "!") => return Value::NIL,
            ("$", "_") => return Value::package(crate::sym!("Any")),
            ("%", "_") => return Value::hash(crate::value::ValueMap::default()),
            ("@", "_") => return Value::real_array(Vec::new()),
            _ => {}
        }
        // Declared further down in this scope: there, but not set.
        if self
            .find_local_slot(code, &sigiled_name(sigil, name))
            .is_some()
        {
            return match sigil {
                "@" => Value::real_array(Vec::new()),
                "%" => Value::hash(crate::value::ValueMap::default()),
                _ => Value::package(crate::sym!("Any")),
            };
        }
        Self::no_such_symbol_failure(&missing_symbol(sigil, name))
    }

    /// The refusal of a store to `sigil::(name)`, kept as `store_name`, when no
    /// variable has that name.
    // Cost: O(l + |name|), l = the slots of the running code.
    pub(super) fn refuse_symbolic_store_miss(
        &self,
        code: &CompiledCode,
        sigil: &str,
        name: &str,
        store_name: &str,
    ) -> Result<(), RuntimeError> {
        // `$::('OUR')::A::x = v` makes the package and the variable: roast asks
        // for it (S02-names/pseudo-6d.t), though rakudo refuses it.
        let known = !matches!(sigil, "$" | "@" | "%")
            || name.starts_with("OUR::")
            || matches!(name, "_" | "/" | "!")
            || self.find_local_slot(code, store_name).is_some()
            || self.get_env_with_main_alias(store_name).is_some();
        if known {
            return Ok(());
        }
        let failure = Self::no_such_symbol_failure(&missing_symbol(sigil, name));
        Err(self
            .failure_to_runtime_error_if_unhandled(&failure)
            .unwrap_or_else(|| RuntimeError::new("No such symbol")))
    }
}
