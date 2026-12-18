//! Resolving a package-qualified routine name (`Q::k`) relative to the
//! packages that enclose the running code.

use super::*;
use crate::qualified::{
    is_global_package, is_qualified, package_ancestors, package_parent, qualified, unqualified_part,
};
use crate::symbol::Symbol;

impl Interpreter {
    /// The fully qualified name a call `Q::k` means when `Q` is imported
    /// or declared inside a package enclosing the running code:
    /// inside a method of `class M::C`, an imported `Q` names its type.
    /// Otherwise, `Q::k` is `M::C::Q::k` or `M::Q::k` if either package
    /// declares `Q`. The innermost enclosing package match wins.
    ///
    /// Rakudo finds `Q` through the lexical scope of the code, which for a
    /// method body is the class block and then the module around it. mutsu
    /// tried only the name as written, so a method of a class or role
    /// declared in `unit module M` could not call `Q::k` from `M`'s own `our
    /// package Q` (Bitcoin's `P2PKH::address self` from `role
    /// Bitcoin::PrivateKey`). The enclosing packages are those of the
    /// current package and of the running method's class.
    // Cost: O(d), d = nesting depth of the current package and method class.
    pub(crate) fn enclosing_qualified_routine_name(&mut self, name: &str) -> Option<String> {
        let name_sym = Symbol::intern(name);
        let prefix_sym = package_parent(name_sym)?;
        // The compunit's imported type is the binding for a short qualifier,
        // even if a namespace with the same name encloses the calling code.
        // An absent member is still looked up in that type's own stash.
        if !is_qualified(prefix_sym)
            && let Some(target) = self.package_type_alias(prefix_sym.as_str())
            && target != prefix_sym.as_str()
        {
            return Some(
                qualified(Symbol::intern(&target), unqualified_part(name_sym))
                    .as_str()
                    .to_string(),
            );
        }
        let mut bases: Vec<Symbol> = package_ancestors(self.current_package_sym()).collect();
        if let Some(class) = self.types.method_class_stack_top_str() {
            bases.extend(package_ancestors(Symbol::intern(class)));
        }
        for anc in bases {
            if is_global_package(anc) {
                continue;
            }
            let package = qualified(anc, prefix_sym);
            // A `my package P` the block of `anc` declared is stored under its
            // mangled name (`M::P\0<id>`) and is no registered package kind:
            // a routine of the block reaches its `our sub`s through the
            // storage the block recorded (#18520).
            if let Some(&storage) = self.types.package_block_types.get(&package)
                && storage != package
            {
                let short = unqualified_part(name_sym);
                let candidate = qualified(storage, short);
                if self.fn_base_name_registered_sym(candidate.as_str(), candidate) {
                    return Some(candidate.as_str().to_string());
                }
            }
            if !self.types.is_known_package(package.as_str()) {
                continue;
            }
            let candidate = qualified(anc, name_sym);
            if self.fn_base_name_registered_sym(candidate.as_str(), candidate) {
                return Some(candidate.as_str().to_string());
            }
        }
        None
    }
}
