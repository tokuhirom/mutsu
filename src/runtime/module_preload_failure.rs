//! The error of a failed BEGIN-time module preload (#11351).
//!
//! A `use` inside a nested block (`our module M { use Dep; }`) is compiled to
//! a `PreloadModule` at the head of the unit plus the in-place `UseModule`.
//! The preload's error is not raised where it happens: the preload runs
//! before the code ahead of the block, which a load may depend on (a
//! `use lib` inside the block, say), and the in-place `use` loads the module
//! again in its proper position.
//!
//! When the module body itself died, though, the preload leaves behind
//! whatever the body registered before it died. The in-place reload then
//! fails on those leftovers (`Redeclaration of routine 'f'`) and hides the
//! real error. So the preload's error is kept, and the in-place `use`
//! reports it if it fails too: the first failure is the one that ran
//! against a clean registry. A module the preload could not find
//! (`X::CompUnit::UnsatisfiedDependency`) left nothing behind and is not
//! kept: the in-place `use` reports its own result for that. A module that
//! was found but whose dependency was not is kept like any other failure
//! (#23205).
//!
//! The load a `use` performs while its unit is parsed (`load_use`) keeps the
//! same record when it leaves such a module to the `use` in position.

use super::*;

/// What a kept error needs to be raised again: its exception, and where it
/// says the compile stopped.
#[derive(Clone)]
pub(crate) struct FailedPreload {
    message: String,
    exception: Option<Value>,
    code: Option<crate::value::RuntimeErrorCode>,
    line: Option<usize>,
    source: Option<(String, String)>,
}

impl FailedPreload {
    // Cost: O(n), n = length of the message and of the failing file.
    fn of(err: &RuntimeError) -> Self {
        Self {
            message: err.message.to_string(),
            exception: err.exception.as_deref().cloned(),
            code: err.code(),
            line: err.line(),
            source: err
                .source_file()
                .zip(err.source_text())
                .map(|(file, text)| (file.to_string(), text.to_string())),
        }
    }

    // Cost: O(1).
    fn into_error(self) -> RuntimeError {
        let mut err = RuntimeError::new(self.message);
        err.exception = self.exception.map(Box::new);
        err.set_code(self.code);
        err.set_line(self.line);
        if let Some((file, text)) = self.source {
            err.set_source_file_text(file, text);
        }
        err
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Keep the error of a preload of `module` whose body died.
    // Cost: O(1) amortized (a copy-on-write table insert).
    pub(crate) fn note_failed_preload(&mut self, module: &str, err: &RuntimeError) {
        if err.is_missing_module(module) || self.world.loaded_modules.read().contains(module) {
            return;
        }
        crate::runtime::cow_table_mut(&mut self.world.module_visibility.write_guard().failed_preloads)
            .entry(module.to_string())
            .or_insert_with(|| FailedPreload::of(err));
    }

    /// The error an in-place `use` of `module` reports when its load failed
    /// with `err`: the preload's, if the preload's module body died first.
    // Cost: O(1).
    pub(crate) fn in_place_use_error(&mut self, module: &str, err: RuntimeError) -> RuntimeError {
        if self.world.module_visibility.read().failed_preloads.is_empty() {
            return err;
        }
        match crate::runtime::cow_table_mut(&mut self.world.module_visibility.write_guard().failed_preloads)
            .remove(module)
        {
            // Not found again, now by the search path in force here.
            Some(_) if err.is_unsatisfied_dependency() => err,
            Some(first) => first.into_error(),
            None => err,
        }
    }
}
