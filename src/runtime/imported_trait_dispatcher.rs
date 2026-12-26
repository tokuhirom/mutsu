//! Routine traits dispatched through an imported `&trait_mod:<is>` (#11530).
//!
//! In Raku a trait applies through the `&trait_mod:<is>` lexically visible at
//! the declaration. A custom `sub EXPORT` can supply that symbol itself, as
//! upstream NativeCall does:
//!
//! ```raku
//! sub EXPORT(|) {
//!     my $native_trait := multi trait_mod:<is>(Routine $r, :$native!) { ... };
//!     Map.new('&trait_mod:<is>' => $native_trait.dispatcher);
//! }
//! ```
//!
//! That `multi` is lexical to `EXPORT`, so its registry rows do not reach the
//! importer. What does reach it is the dispatcher value, which carries its
//! candidates (`sub_value_from_multi_candidates`). mutsu applies a trait by
//! calling `trait_mod:<is>` by name, so these helpers make that call try the
//! imported dispatcher first, then fall back to the registry when none of the
//! dispatcher's candidates accepts the trait. The fallback keeps the
//! candidates the importer reaches some other way (its own `multi`s, an
//! `is export` import) in play.

use super::*;
use crate::runtime::dispatch_key;
use crate::symbol::Symbol;

impl Interpreter {
    /// The `&name` dispatcher a custom `sub EXPORT` installed into the
    /// running scope, when it is one that carries candidates.
    // Cost: O(1) expected.
    pub(crate) fn imported_trait_dispatcher(&self, name: &str) -> Option<Value> {
        let name_sym = Symbol::lookup(name)?;
        // A block-scoped `use` binds an imported trait family in the block's
        // lexical import set (ADR-8751 stage 2): the declarations the block
        // runs apply their traits through it.
        if let Some(value) = self.lexical_trait_dispatcher(name_sym) {
            return Some(value);
        }
        if !self.module.export_amp_override_names.contains(&name_sym) {
            return None;
        }
        // The unit running the declaration imported its own `&name`: a routine
        // called later from another unit (`NatB::copyit` called by a script
        // that loaded `NatC` first) must apply traits through what ITS unit
        // imported, not the caller's env, which holds the plain `is export`
        // import of an earlier importer without the `sub EXPORT` candidates.
        let own = self.executing_source_file_sym().and_then(|file| {
            self.module
                .unit_imported_callables
                .get(&(file, name_sym))
                .cloned()
        });
        let value = match own {
            Some(own) => own,
            None => dispatch_key::with_amp_name(name, |amp| self.env.get(amp).cloned())?,
        };
        match value.view() {
            ValueView::Sub(data)
                if data
                    .env
                    .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates()) =>
            {
                Some(value.clone())
            }
            _ => None,
        }
    }

    /// The dispatcher an open block's lexical import set binds the trait
    /// family `name` to. Traits apply while the declaration runs, so the sets
    /// are the ones open now (`active_lexical_import_chain`), as for a lookup
    /// by a run-time name.
    // Cost: O(1) when no lexical import set binds a trait family; else O(s),
    // s = open import scopes' sets.
    pub(super) fn lexical_trait_dispatcher(&self, name: Symbol) -> Option<Value> {
        if !self.module.lexical_imports.read().binds_trait_family {
            return None;
        }
        let mut chain = self.active_lexical_import_chain();
        {
            let tables = self.module.lexical_imports.read();
            chain.retain(|id| tables.trait_sets.contains(id));
        }
        match self.module.lexical_import_binding(&chain, name)? {
            crate::runtime::lexical_imports::LexicalImport::Code(value) => Some(value),
            crate::runtime::lexical_imports::LexicalImport::Routine(_) => None,
        }
    }

    /// Whether any `name` (`trait_mod:<is>`) handler is reachable from the
    /// running scope: a registered proto, multi or plain sub, or an imported
    /// dispatcher.
    // Cost: as `has_multi_candidates`, plus O(1).
    pub(crate) fn has_trait_mod_handler(&mut self, name: &str) -> bool {
        self.has_proto(name)
            || self.has_multi_candidates(name)
            || self.has_function(name)
            || self.imported_trait_dispatcher(name).is_some()
    }

    /// Apply the trait handler `name` to `args` through the imported
    /// dispatcher. `None` when there is none, or when none of its candidates
    /// accepts the call: the caller then dispatches by name, as before.
    // Cost: one candidate selection over the imported dispatcher's candidates.
    pub(crate) fn try_imported_trait_mod(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let dispatcher = self.imported_trait_dispatcher(name)?;
        match self.call_sub_value(dispatcher, args.to_vec()) {
            Err(e) if Self::is_trait_mod_no_candidate(&e) => None,
            other => Some(other),
        }
    }

    /// Apply the trait handler `name` through the dispatcher an open block's
    /// lexical import set binds (ADR-8751). `None` when there is none, or when
    /// none of its candidates accepts the call. Unlike
    /// [`Self::try_imported_trait_mod`] it does not consult a `sub EXPORT`
    /// hook's `&name` env binding: the sites that use it dispatch by name
    /// otherwise, and keep doing so.
    // Cost: O(1) when no lexical import set binds a trait family; else one
    // candidate selection over the dispatcher's candidates.
    pub(crate) fn try_lexical_trait_mod(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let dispatcher = self.lexical_trait_dispatcher(Symbol::lookup(name)?)?;
        match self.call_sub_value(dispatcher, args.to_vec()) {
            Err(e) if Self::is_trait_mod_no_candidate(&e) => None,
            other => Some(other),
        }
    }

    /// [`Self::try_lexical_trait_mod`], else the by-name dispatch.
    // Cost: as `try_lexical_trait_mod`, plus the by-name dispatch.
    pub(crate) fn call_trait_mod_lexical_first(
        &mut self,
        name: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.at_trait_time(|interp| match interp.try_lexical_trait_mod(name, &args) {
            Some(result) => result,
            None => interp.call_function(name, args),
        })
    }

    /// Whether `name` has a handler in the registry or in an open block's
    /// lexical import set (no `sub EXPORT` hook's env binding; see
    /// [`Self::try_lexical_trait_mod`]).
    /// A lone `sub trait_mod:<is>` is a handler as a `multi` is.
    // Cost: as `has_multi_candidates`, plus O(s) for the open sets.
    pub(crate) fn has_registry_or_lexical_trait_mod(&mut self, name: &str) -> bool {
        self.has_proto(name)
            || self.has_multi_candidates(name)
            || self.has_function(name)
            || Symbol::lookup(name).is_some_and(|sym| self.lexical_trait_dispatcher(sym).is_some())
    }

    /// [`Self::try_imported_trait_mod`], else the by-name dispatch.
    // Cost: as `try_imported_trait_mod`, plus the by-name dispatch.
    pub(crate) fn call_trait_mod(
        &mut self,
        name: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        self.at_trait_time(|interp| match interp.try_imported_trait_mod(name, &args) {
            Some(result) => result,
            None => interp.call_function(name, args),
        })
    }
}
