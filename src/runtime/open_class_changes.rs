//! What a `BEGIN` in a class body changes in the class it is written in
//! (`class A { BEGIN A.^add_method("m", method { 7 }) }`, #24315).
//!
//! The parser runs such a `BEGIN` before the class is declared, so the change
//! goes to an empty stand-in of the class's name. The declaration builds the
//! class anew, so the changes are recorded here and made again on it.
use super::*;

/// One of the metamodel's changing methods, given the type and its arguments.
pub(crate) type ClassChange =
    fn(&mut Interpreter, Vec<Value>) -> Result<Value, crate::value::RuntimeError>;

impl Interpreter {
    /// Make `change` to the type `args[0]`, and record it when that type is a
    /// class still being declared.
    // Cost: O(1) beside the change; O(a) for a recorded one, a = arguments.
    pub(crate) fn change_class(
        &mut self,
        change: ClassChange,
        args: &[Value],
    ) -> Result<Value, crate::value::RuntimeError> {
        let Some(name) = self.class_still_open(args) else {
            return change(self, args.to_vec());
        };
        self.types.ensure_stub_class_def(&name);
        let answer = change(self, args.to_vec())?;
        self.types
            .open_class_changes
            .entry(name)
            .or_default()
            .push((change, args.to_vec()));
        Ok(answer)
    }

    /// The name of the class `args[0]` when a `BEGIN` runs before the class's
    /// declaration did.
    // Cost: O(1).
    fn class_still_open(&self, args: &[Value]) -> Option<String> {
        if !self.control.in_begin_time() {
            return None;
        }
        let ValueView::Package(name) = args.first()?.view() else {
            return None;
        };
        let name = name.resolve();
        if self.types.open_class_changes.contains_key(&name) {
            return Some(name);
        }
        let registry = self.types.registry();
        let known = registry.classes.contains_key(&name)
            || registry.roles.contains_key(&name)
            || crate::compile_shared::is_builtin_type(&name);
        (!known).then_some(name)
    }

    /// Make the recorded changes on the class stored as `name`, which its
    /// declaration has just registered. A lexical class is stored under a
    /// name of its declaration's own, but its `BEGIN` knew the written one.
    // Cost: O(1) without a recorded change; else the changes.
    pub(crate) fn repeat_open_class_changes(
        &mut self,
        name: &str,
    ) -> Result<(), crate::value::RuntimeError> {
        if self.types.open_class_changes.is_empty() {
            return Ok(());
        }
        let written = name.split('\0').next().unwrap_or(name);
        let changes = if let Some(changes) = self.types.open_class_changes.remove(written) {
            if written != name {
                self.types.registry_mut().classes.remove(written);
                // The next entry of the enclosing code may register it again.
                self.types
                    .open_class_changes
                    .insert(name.to_string(), changes.clone());
            }
            changes
        } else if let Some(changes) = self.types.open_class_changes.get(name) {
            changes.clone()
        } else {
            return Ok(());
        };
        let class = Value::package(crate::symbol::Symbol::intern(name));
        for (change, mut args) in changes {
            args[0] = class.clone();
            change(self, args)?;
        }
        Ok(())
    }

    /// `A.^add_trustee(B)`: what `trusts B` in the body of `A` declares.
    // Cost: O(t), t = the classes `A` trusts.
    pub(crate) fn mop_add_trustee(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, crate::value::RuntimeError> {
        if let [class, trusted, ..] = args.as_slice() {
            let class = self.mop_receiver_owner(class);
            let trusted = self.mop_receiver_owner(trusted);
            let mut registry = self.types.registry_mut();
            let entry = registry.class_trusts.entry(class).or_default();
            if !entry.contains(&trusted) {
                entry.push(trusted);
            }
        }
        Ok(Value::NIL)
    }
}
