//! The one builder of a process entry's interpreter (#20184).
//!
//! A program's own interpreter is built here, for the entry that runs it: the
//! `mutsu` binary, the REPL, `--doc`'s `DOC INIT` blocks, the library API.
//! Every other interpreter is a fork made for another thread's work
//! (`worker_cue.rs`).

use super::*;

/// The process entry an interpreter is built for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Entry {
    /// The `mutsu` binary running a program: output is written as it is
    /// produced, and a worker thread's `exit` is handed to this interpreter,
    /// which runs the END phasers before the process ends (ADR-11617).
    Program,
    /// The interactive REPL: `<repl>` is its program, and output is written
    /// as it is produced.
    Repl,
    /// A REPL session the caller drives line by line and whose output it
    /// collects (the wasm site).
    ReplSession,
    /// `--doc`'s `DOC INIT` blocks, whose output is collected.
    DocInit,
    /// A library call that evaluates a program and returns its output.
    Library,
}

impl Interpreter {
    /// The interpreter of a process entry (see the module docs).
    // Cost: the construction (`Interpreter::new`) and O(1) setup.
    pub fn for_entry(entry: Entry) -> Self {
        let mut interpreter = Interpreter::new();
        match entry {
            Entry::Program => {
                interpreter.io.set_immediate_stdout(true);
                interpreter.control.adopt_worker_exits();
            }
            Entry::Repl => {
                interpreter.set_program_path("<repl>");
                interpreter.io.set_immediate_stdout(true);
            }
            Entry::ReplSession => interpreter.set_program_path("<repl>"),
            Entry::DocInit | Entry::Library => {}
        }
        interpreter
    }
}
