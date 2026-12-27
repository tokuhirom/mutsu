//! Whether a parse may read the files of the modules its unit names.
//!
//! A `use Foo` makes the parser look `Foo` up in the search path and scan its
//! exports, so the result depends on files beside the source, and a relative
//! `use lib` makes it depend on the current directory. A caller that wants the
//! result to depend on the source alone parses under [`NoModuleFiles`]: only
//! the modules built into the crate are found then (#24919).

use std::cell::Cell;

thread_local! {
    static NO_MODULE_FILES: Cell<bool> = const { Cell::new(false) };
}

/// Whether the parse in progress must not look for a module in the file system.
// Cost: O(1).
pub(in crate::parser) fn no_module_files() -> bool {
    NO_MODULE_FILES.with(Cell::get)
}

/// Keeps this thread's parses away from module files until dropped. Nests: the
/// previous state is restored on drop.
pub(crate) struct NoModuleFiles {
    previous: bool,
}

impl NoModuleFiles {
    // Cost: O(1).
    pub(crate) fn enter() -> Self {
        Self {
            previous: NO_MODULE_FILES.with(|flag| flag.replace(true)),
        }
    }
}

impl Drop for NoModuleFiles {
    fn drop(&mut self) {
        NO_MODULE_FILES.with(|flag| flag.set(self.previous));
    }
}
