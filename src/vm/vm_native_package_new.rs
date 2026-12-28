//! `.new` on a built-in class, built without the interpreter's `dispatch_new`.

use super::*;

impl Interpreter {
    /// The result of `class_name.new(|args)` when one of the native
    /// constructors applies. Each marks the dispatch pure: it writes nothing to
    /// the caller's environment.
    // Cost: O(1) for a class with no native constructor, else the construction.
    pub(super) fn try_native_package_new(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // Native built-in construction: `Buf`/`Blob` (byte overlay), `utf8`/
        // `utf16` (code units), `Uni` (codepoints), `Version`/`Duration`/
        // `StrDistance`/`Stash`/empty-instance handles — pure data builds the Interpreter
        // performs directly instead of routing through `dispatch_new`.
        // An augmented `multi method new` (MONKEY-TYPING on a builtin class,
        // e.g. DateTime) must reach dispatch_new's candidate merge — skip
        // the pure-native fork when user candidates exist.
        if !self.has_user_method(class_name.as_str(), "new")
            && let Some(result) = self.try_native_builtin_construct(class_name, args)
        {
            self.dispatch.method_dispatch_pure = true;
            return Some(result);
        }
        // Native QuantHash construction: `Set`/`SetHash`/`Bag`/`BagHash`/`Mix`/
        // `MixHash`.new(...) — pure element counting + optional parameterized
        // type-check / container-metadata tag, no env / registry / user code.
        // Built directly via the single `try_native_quanthash_construct` impl the
        // interpreter's `dispatch_new` also delegates to.
        if !self
            .types
            .user_declared_classes
            .contains(class_name.as_str())
            && let Some(result) = self.try_native_quanthash_construct_for_package(class_name, args)
        {
            self.dispatch.method_dispatch_pure = true;
            return Some(result);
        }
        // Native aggregate construction: `Array`/`List`/`Positional`/`array`/
        // `Hash`/`Map`.new(...) — shaped-dim parsing + parameterized type check +
        // container-metadata tag, no env / registry / user code. Built directly via
        // the single `try_native_array_construct` / `try_native_hash_construct`
        // impls the interpreter's `dispatch_new` also delegates to.
        if !self
            .types
            .user_declared_classes
            .contains(class_name.as_str())
            && let Some(result) = self.try_native_aggregate_construct_for_package(class_name, args)
        {
            self.dispatch.method_dispatch_pure = true;
            return Some(result);
        }
        // Native IO::Path family construction: `IO::Path`/`IO::Path::Unix`/`::Win32`/
        // `::Cygwin`/`::QNX`.new(...) — pure path-string assembly (positional path
        // or basename/dirname/volume/CWD/SPEC pairs), no FS / cwd / env / user code
        // (registry reads + a one-time SPEC-subclass registration, which the VM
        // owns). Built via the single `build_io_path_instance` impl the
        // interpreter's `dispatch_new` arm also delegates to.
        if let Some(result) = self.try_native_io_path_construct(class_name, args) {
            self.dispatch.method_dispatch_pure = true;
            return Some(result);
        }
        // Native Failure construction: `Failure.new($exception?)` — pure data
        // assembly reading only VM-owned state (`$!` from env, the exception's MRO
        // from the registry), no FS / process / user code. Built via the single
        // `build_native_failure_value` impl the interpreter's
        // `dispatch_new_and_constructors` arm also delegates to.
        // A class derived from `Failure` inherits this constructor unless it
        // declares its own `new` (#20062).
        if self.failure_new_applies(class_name) {
            self.dispatch.method_dispatch_pure = true;
            return Some(self.build_native_failure_of(class_name, args));
        }
        // Native Seq construction: `Seq.new($iterator?)` — registers the
        // iterator into the VM-owned predictive/deferred carrier tables (no
        // eager pull, no FS / process / user code). Built via the single
        // `try_native_seq_construct` impl the interpreter's `dispatch_new` arm
        // also delegates to. (A user subclass `class S is Seq` resolves to its
        // own class name and is left to the interpreter.)
        if class_name == crate::sym!("Seq") {
            self.dispatch.method_dispatch_pure = true;
            return Some(self.native_seq_new(args));
        }
        // Native IO::Socket::INET construction: `IO::Socket::INET.new(...)` —
        // the real bind/connect writes only VM-owned `io_handles` state (same
        // shape as the native `IO::Path.open`). Built via the single
        // `dispatch_socket_inet_new` impl the interpreter's `dispatch_new` arm
        // also delegates to. (A user subclass resolves to its own class name and
        // is left to the interpreter.)
        if class_name == crate::sym!("IO::Socket::INET") {
            self.dispatch.method_dispatch_pure = true;
            return Some(self.dispatch_socket_inet_new(args));
        }
        None
    }
}
