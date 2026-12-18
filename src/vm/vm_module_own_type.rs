//! A loaded module's routine names its own package's type before the
//! importing program's type of the same short name (#18677).

use super::*;

impl Interpreter {
    /// The file-scope lexical type `name` (unqualified) of the `unit` module
    /// whose package is running (`unit module M; my class R`), recorded under
    /// its type-only key in the unit's bucket when the module loaded. Such a
    /// declaration is lexically visible to the module's routines, so it
    /// shadows a type of the same spelling the program that loaded the module
    /// binds in the env the routine runs against.
    // Cost: O(1), one bucket probe.
    pub(super) fn module_own_type_shadowing_global(&self, name: &str) -> Option<Symbol> {
        if crate::qualified::is_qualified_str(name)
            || crate::qualified::is_global_package(self.current_package_sym())
        {
            return None;
        }
        let key = crate::runtime::term_names::lexical_type_key(name);
        let lexicals = self.lexicals.unit_lexicals.read();
        let value = lexicals
            .get(self.current_package_sym().as_str())?
            .get(&key)?;
        match value.view() {
            ValueView::Package(storage) => Some(storage),
            _ => None,
        }
    }

    /// The running class itself when the unqualified bareword `name` is its
    /// own name (`Style.new` in a method of `class Style`). The class
    /// declaration binds the name in the scope that lexically encloses every
    /// one of its methods, so neither a term of the calling code nor an
    /// import of another unit on the routine stack can be what it means
    /// (#20529: Terminal::Table's `Style.default`, called from a module that
    /// imported Getopt::Advance's own `class Style`, built the caller's type).
    // Cost: O(p), p = enclosing packages of the running one.
    pub(super) fn class_self_reference(&self, name: &str, name_sym: Symbol) -> Option<Value> {
        if crate::qualified::is_qualified(name_sym) {
            return None;
        }
        // The method's class, while the innermost routine is that method (a
        // sub it calls is not inside the class body).
        // Only the name as declared: `class Style::Line` binds no bare `Line`
        // (Terminal::Table's `Line.new` in it is another class).
        let class = self.types.method_class_stack_top_sym()?;
        if class.as_str() != name || !self.types.has_class(class.as_str()) {
            return None;
        }
        let routine = self
            .routine_stack()
            .iter()
            .rev()
            .find(|frame| !frame.is_block)?;
        (routine.package == class).then(|| Value::package(class))
    }
}
