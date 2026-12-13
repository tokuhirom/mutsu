//! A parameterized constraint's type arguments as the checking scope means
//! them (#21586).

use crate::runtime::Interpreter;
use crate::value::ValueView;

impl Interpreter {
    /// The type a bare type argument of a parameterized constraint names when
    /// a lexical `constant` (or another term binding) in the checking scope
    /// rebinds it to a type object: under `my constant Int = Str`, `R[Int]`
    /// means `R[Str]`, as on rakudo (#21586). `None` when the name means
    /// itself. `type_alias_target` leaves a core type name alone (it runs on
    /// every check of a parameterization), so this asks the term binding
    /// directly.
    // Cost: O(n) plus one term-binding probe, n = the argument's length.
    pub(in crate::runtime) fn rebound_type_arg_name(&self, arg: &str) -> Option<String> {
        if arg.is_empty() || arg.contains(['[', '(', ':', ' ', '\u{0}']) {
            return None;
        }
        let bound = self.type_name_binding(arg)?;
        match bound.view() {
            ValueView::Package(name) if name.as_str() != arg => Some(name.resolve()),
            _ => None,
        }
    }
}
