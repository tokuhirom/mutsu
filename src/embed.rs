//! The supported embedding API (ADR-22524 D9): run Raku code from Rust and
//! get the result.
//!
//! ```no_run
//! use mutsu::embed::{Raku, RakuValue};
//!
//! let mut raku = Raku::builder().build();
//! let out = raku.run("sub double($x) { $x * 2 }; say double(21)").unwrap();
//! assert_eq!(out.stdout, "42\n");
//! // The interpreter keeps its state between calls.
//! let v = raku.call("double", &[RakuValue::Int(5)]).unwrap();
//! assert_eq!(v, RakuValue::Int(10));
//! ```
//!
//! This module is the only part of `mutsu` that follows semver (ADR-22524
//! D8): everything else the crate exports is for mutsu's own binaries and
//! may change in any release. The NaN-boxed `Value` never crosses this
//! boundary; values are converted to and from the plain [`RakuValue`].

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

/// The callback of [`RakuBuilder::output`]: called with each piece of text
/// the program writes, and whether it went to `$*ERR`.
type OutputFn = Arc<Mutex<dyn FnMut(&str, bool) + Send>>;

/// Builds a [`Raku`].
#[derive(Clone, Default)]
pub struct RakuBuilder {
    stream_output: bool,
    output: Option<OutputFn>,
    args: Vec<String>,
    program_name: Option<String>,
    lib_paths: Vec<String>,
    bundle_dir: Option<PathBuf>,
    precomp: bool,
    thread_stack_size: Option<usize>,
}

impl std::fmt::Debug for RakuBuilder {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("RakuBuilder")
            .field("stream_output", &self.stream_output)
            .field("output", &self.output.as_ref().map(|_| "<callback>"))
            .field("args", &self.args)
            .field("program_name", &self.program_name)
            .field("lib_paths", &self.lib_paths)
            .field("bundle_dir", &self.bundle_dir)
            .field("precomp", &self.precomp)
            .field("thread_stack_size", &self.thread_stack_size)
            .finish()
    }
}

impl RakuBuilder {
    /// Write the program's output to the process's stdout and stderr as it is
    /// produced, instead of collecting it into [`Output`].
    pub fn stream_output(mut self, on: bool) -> Self {
        self.stream_output = on;
        self
    }

    /// Hand everything the program writes to `callback` as it is written:
    /// the text, and `true` when it went to `$*ERR`. The callback runs on the
    /// thread that drives the interpreter; output of Raku threads (`start`)
    /// reaches it when the main program collects their results. With a
    /// callback, [`Output`]'s `stdout` and `stderr` stay empty, and
    /// [`RakuBuilder::stream_output`] has no effect.
    pub fn output(mut self, callback: impl FnMut(&str, bool) + Send + 'static) -> Self {
        self.output = Some(Arc::new(Mutex::new(callback)));
        self
    }

    /// The program's arguments (`@*ARGS`).
    pub fn args<I, S>(mut self, args: I) -> Self
    where
        I: IntoIterator<Item = S>,
        S: Into<String>,
    {
        self.args = args.into_iter().map(Into::into).collect();
        self
    }

    /// The program's name (`$*PROGRAM-NAME`); `-e` when not set, as for
    /// `mutsu -e`.
    pub fn program_name(mut self, name: impl Into<String>) -> Self {
        self.program_name = Some(name.into());
        self
    }

    /// Add a module search directory (the `-I` slot of the search order). No
    /// other search location is added on the embedder's behalf.
    pub fn lib_path(mut self, path: impl AsRef<Path>) -> Self {
        self.lib_paths
            .push(path.as_ref().to_string_lossy().into_owned());
        self
    }

    /// A directory of bundled distributions (`<dir>/<Dist>/lib`, the layout
    /// of the binary's `modules/`), searched after every other location.
    /// Without it only the core modules built into the crate (`Test`,
    /// `NativeCall`, ...) are there: an embedder gets no bundle found through
    /// `MUTSU_BUNDLE_DIR` or the executable's location. The core modules are
    /// always the built-in ones, whatever `dir` holds.
    pub fn bundle_dir(mut self, dir: impl AsRef<Path>) -> Self {
        self.bundle_dir = Some(dir.as_ref().to_path_buf());
        self
    }

    /// Cache compiled modules on disk (mutsu's precompilation store, as the
    /// binary does). Off by default: an embedder writes no files unless it
    /// asks to.
    pub fn precompile_modules(mut self, on: bool) -> Self {
        self.precomp = on;
        self
    }

    /// The size, in bytes, of the stack of the thread that will run the
    /// interpreter. With it, deep Raku recursion ends in a catchable "too
    /// deep recursion" error instead of overflowing the thread's stack.
    /// Without it the thread is unguarded.
    pub fn thread_stack_size(mut self, bytes: usize) -> Self {
        self.thread_stack_size = Some(bytes);
        self
    }

    /// Build the interpreter on the calling thread.
    // Cost: the interpreter's construction.
    pub fn build(self) -> Raku {
        crate::gc_register_main_thread();
        if let Some(bytes) = self.thread_stack_size {
            crate::arm_stack_guard(bytes);
        }
        let mut interpreter = Interpreter::for_entry(crate::Entry::Library);
        crate::builtin_core::install();
        interpreter
            .module
            .pin_bundled_lib_paths(bundle_search_paths(self.bundle_dir.as_deref()));
        let collects_output = self.output.is_none() && !self.stream_output;
        interpreter.set_immediate_stdout(self.output.is_none() && self.stream_output);
        if let Some(callback) = self.output {
            interpreter.set_output_callback(Some(callback));
        }
        interpreter.set_precomp_enabled(self.precomp);
        for path in self.lib_paths {
            interpreter.add_lib_path(path);
        }
        interpreter.set_program_path(self.program_name.as_deref().unwrap_or("-e"));
        interpreter.set_args(self.args.into_iter().map(Value::str).collect());
        Raku {
            interpreter,
            collects_output,
        }
    }
}

/// The bundled-distribution search paths of an embedded interpreter: the
/// distributions in `dir`, with the built-in core library standing where
/// `Rakudo-Core` sorts among them.
// Cost: O(d), d = entries of `dir`.
fn bundle_search_paths(dir: Option<&Path>) -> Vec<String> {
    const CORE: &str = "Rakudo-Core";
    let dist_of = |lib: &str| -> String {
        Path::new(lib)
            .parent()
            .and_then(Path::file_name)
            .map(|name| name.to_string_lossy().into_owned())
            .unwrap_or_default()
    };
    let mut libs: Vec<(String, String)> = dir
        .map(crate::bundle_paths::scan)
        .unwrap_or_default()
        .into_iter()
        .map(|lib| (dist_of(&lib), lib))
        .filter(|(dist, _)| dist != CORE)
        .collect();
    libs.push((
        CORE.to_owned(),
        crate::bundle_paths::BUILTIN_CORE_LIB.to_owned(),
    ));
    libs.sort();
    libs.into_iter().map(|(_, lib)| lib).collect()
}

/// An embedded Raku interpreter. It keeps its state between calls, so a
/// program run first can declare routines that [`Raku::call`] calls later.
///
/// `Send` but not `Sync`: move it to another thread if you like, and use it
/// from one thread at a time.
pub struct Raku {
    interpreter: Interpreter,
    /// Whether output is collected into [`Output`] (neither streamed nor
    /// handed to an output callback).
    collects_output: bool,
}

impl std::fmt::Debug for Raku {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Raku").finish_non_exhaustive()
    }
}

/// What a run printed and how it ended.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Output {
    /// What the program wrote to `$*OUT` (empty when output is streamed).
    pub stdout: String,
    /// What the program wrote to `$*ERR` (empty when output is streamed).
    pub stderr: String,
    /// The status `exit` set, or 0 when the program ran off its end.
    pub exit_code: i32,
    /// Whether the program called `exit`. It ends the run, not the host.
    pub exited: bool,
}

/// How a run failed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ErrorKind {
    /// The source did not compile; nothing ran.
    Compile,
    /// An exception nothing caught.
    Runtime,
}

/// A failed run or call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Error(Box<ErrorData>);

#[derive(Debug, Clone, PartialEq, Eq)]
struct ErrorData {
    kind: ErrorKind,
    message: String,
    type_name: Option<String>,
    line: Option<usize>,
    column: Option<usize>,
    output: Output,
}

impl Error {
    /// Whether the source failed to compile or the run raised.
    pub fn kind(&self) -> ErrorKind {
        self.0.kind
    }

    /// The exception's message.
    pub fn message(&self) -> &str {
        &self.0.message
    }

    /// The exception's type (`X::AdHoc`, `X::Syntax::Confused`, ...), when
    /// there is an exception object.
    pub fn type_name(&self) -> Option<&str> {
        self.0.type_name.as_deref()
    }

    /// 1-based line, when known.
    pub fn line(&self) -> Option<usize> {
        self.0.line
    }

    /// 1-based column, when known.
    pub fn column(&self) -> Option<usize> {
        self.0.column
    }

    /// What the program printed before it failed (empty when streamed).
    pub fn output(&self) -> &Output {
        &self.0.output
    }
}

impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0.message)
    }
}

impl std::error::Error for Error {}

/// A Raku value, copied out of (or into) the interpreter.
#[derive(Debug, Clone, PartialEq)]
pub enum RakuValue {
    /// `Nil`, or an undefined value (a type object).
    Nil,
    Bool(bool),
    Int(i64),
    /// An `Int` outside the `i64` range, in decimal.
    BigInt(String),
    Num(f64),
    /// A `Rat` in lowest terms.
    Rat {
        numerator: i64,
        denominator: i64,
    },
    Str(String),
    /// A `List`, `Array` or `Seq`, element by element.
    List(Vec<RakuValue>),
    /// A `Hash` or `Map`, keyed by the keys' string form.
    Hash(BTreeMap<String, RakuValue>),
    /// Anything else: its type's name and its `.raku`.
    Other {
        type_name: String,
        raku: String,
    },
}

/// One problem [`check`] found.
pub use crate::analysis::{Diagnostic, Severity};

/// Parse and analyse `source` without running any of it (no `BEGIN` block,
/// no `use`d module's mainline), for hosts that validate before running.
pub fn check(source: &str) -> Vec<Diagnostic> {
    crate::analysis::check(source)
}

impl Raku {
    /// A builder with the defaults: output collected, no arguments, no extra
    /// module paths, no files written.
    pub fn builder() -> RakuBuilder {
        RakuBuilder::default()
    }

    /// Run `source` as a program.
    // Cost: the program's parse and run.
    pub fn run(&mut self, source: &str) -> Result<Output, Error> {
        self.begin_run();
        let result = self.interpreter.run(source);
        self.finish_run(result)
    }

    /// Run the program in the file at `path`; its name becomes
    /// `$*PROGRAM-NAME`.
    // Cost: reading the file plus the program's parse and run.
    pub fn run_file(&mut self, path: impl AsRef<Path>) -> Result<Output, Error> {
        let path: PathBuf = path.as_ref().to_path_buf();
        let source = std::fs::read_to_string(&path).map_err(|e| {
            plain_error(
                ErrorKind::Compile,
                format!("cannot read {}: {e}", path.display()),
            )
        })?;
        self.interpreter.set_program_path(&path.to_string_lossy());
        self.run(&source)
    }

    /// Call the routine `name` that an earlier [`Raku::run`] declared, with
    /// positional arguments, and return its result. A routine the program
    /// declared wins over a builtin of the same name, as a call in the
    /// program does; a name the program never declared calls the builtin.
    // Cost: the call, plus O(n) to convert the arguments and the result, plus
    // one declared-routine lookup by name.
    pub fn call(&mut self, name: &str, args: &[RakuValue]) -> Result<RakuValue, Error> {
        self.begin_run();
        let args = args.iter().map(to_value).collect::<Result<Vec<_>, _>>()?;
        let result = match self.declared_routine(name) {
            Some(routine) => self.interpreter.call_sub_value(routine, args),
            None => self.interpreter.call_function(name, args),
        };
        match result {
            Ok(value) => Ok(self.value_out(&value)),
            Err(err) => Err(self.error_of(&err)),
        }
    }

    /// The code object of the routine `name` that the program declared, so
    /// [`Raku::call`] reaches it before a builtin of the same name (#22576).
    // Cost: one declared-routine lookup by name, plus the `&name` resolution.
    fn declared_routine(&self, name: &str) -> Option<Value> {
        if !self.interpreter.has_declared_function(name) {
            return None;
        }
        let routine = self.interpreter.resolve_code_var(name);
        matches!(
            routine.view(),
            ValueView::Sub(_) | ValueView::Routine { .. }
        )
        .then_some(routine)
    }

    /// Evaluate `source` in the interpreter's mainline scope, as the REPL
    /// does, and return the value of its last statement. Declarations persist
    /// into later evaluations, runs and calls: after `my $x = 41`, evaluating
    /// `$x + 1` gives 42. A source whose last statement has no value (a
    /// declaration of a routine or a class) gives [`RakuValue::Nil`].
    ///
    /// What the code prints is collected, streamed or handed to the output
    /// callback as for [`Raku::run`]; collected output that is not returned
    /// here is dropped at the next call.
    // Cost: the source's parse and run, plus O(n) to convert the result.
    pub fn eval(&mut self, source: &str) -> Result<RakuValue, Error> {
        self.begin_run();
        // `run` reports a source's value as "top of stack, else the last topic
        // set", and both survive between runs: drop the previous one's.
        self.interpreter.clear_last_value();
        match self.interpreter.run_value_tail(source) {
            Ok(_) => {
                let value = self.interpreter.take_last_value();
                Ok(match value {
                    Some(value) => self.value_out(&value),
                    None => RakuValue::Nil,
                })
            }
            Err(err) => Err(self.error_of(&err)),
        }
    }

    /// Make `$*IN` read `text` and then reach end of file, instead of the
    /// process's standard input. Each call replaces what is left of the last
    /// one.
    // Cost: O(n) to copy `text`.
    pub fn set_input(&mut self, text: impl Into<String>) {
        self.interpreter
            .set_stdin_input(Some(text.into().into_bytes()));
    }

    /// Set `$*PROGRAM-NAME` (and `$?FILE` of later code) for the runs and
    /// evaluations that follow.
    // Cost: O(1).
    pub fn set_program_name(&mut self, name: impl AsRef<str>) {
        self.interpreter.set_program_path(name.as_ref());
    }

    /// The `.raku` of `value`, as the interpreter renders it.
    // Cost: O(n) to convert `value`, plus the `.raku` call.
    pub fn raku(&mut self, value: &RakuValue) -> Result<String, Error> {
        self.begin_run();
        let value = to_value(value)?;
        match self
            .interpreter
            .call_method_with_values(value, "raku", Vec::new())
        {
            Ok(text) => Ok(text.to_string_value()),
            Err(err) => Err(self.error_of(&err)),
        }
    }

    fn begin_run(&mut self) {
        self.interpreter.io.clear_output();
        let _ = self.interpreter.io.take_stderr_output();
        self.interpreter.reset_exit_for_next_run();
    }

    fn take_output(&mut self) -> Output {
        let exited = self.interpreter.control.exit_requested();
        let exit_code = if exited {
            self.interpreter.control.exit_code() as i32
        } else {
            0
        };
        let (stdout, stderr) = if self.collects_output {
            (
                self.interpreter.io.take_output(),
                self.interpreter.io.take_stderr_output(),
            )
        } else {
            self.interpreter.flush_stderr_buffer();
            (String::new(), String::new())
        };
        Output {
            stdout,
            stderr,
            exit_code,
            exited,
        }
    }

    fn finish_run(&mut self, result: Result<String, RuntimeError>) -> Result<Output, Error> {
        match result {
            Ok(_) => Ok(self.take_output()),
            Err(err) => Err(self.error_of(&err)),
        }
    }

    fn error_of(&mut self, err: &RuntimeError) -> Error {
        let output = self.take_output();
        let type_name = err.exception.as_deref().map(crate::value::what_type_name);
        let kind = if err.code().is_some()
            || type_name
                .as_deref()
                .is_some_and(|t| t.starts_with("X::Comp") || t.starts_with("X::Syntax"))
        {
            ErrorKind::Compile
        } else {
            ErrorKind::Runtime
        };
        Error(Box::new(ErrorData {
            kind,
            message: err.message.to_string(),
            type_name,
            line: err.line(),
            column: err.column(),
            output,
        }))
    }

    fn value_out(&mut self, value: &Value) -> RakuValue {
        let value = value.deref_container();
        match value.view() {
            ValueView::Nil | ValueView::Package(_) => RakuValue::Nil,
            // An item container (`$(True)`, and what a Hash holds a Bool in)
            // is what it holds: a host has no containers. An itemized Array
            // or Hash is no `Scalar`; it is marked on the Array or Hash.
            ValueView::Scalar(held) => self.value_out(held),
            ValueView::Bool(b) => RakuValue::Bool(b),
            ValueView::Int(n) => RakuValue::Int(n),
            ValueView::BigInt(n) => RakuValue::BigInt(n.to_string()),
            ValueView::Num(n) => RakuValue::Num(n),
            ValueView::Rat(numerator, denominator) => RakuValue::Rat {
                numerator,
                denominator,
            },
            ValueView::Str(s) => RakuValue::Str(s.to_string()),
            ValueView::Array(data, _) => {
                let items: Vec<Value> = data.as_slice().to_vec();
                RakuValue::List(items.iter().map(|v| self.value_out(v)).collect())
            }
            ValueView::Seq(_) | ValueView::Slip(_) => {
                let items = Interpreter::value_to_list(&value);
                RakuValue::List(items.iter().map(|v| self.value_out(v)).collect())
            }
            ValueView::Hash(map) => {
                let pairs: Vec<(String, Value)> = map
                    .iter()
                    .map(|(k, v)| (k.to_string(), v.clone()))
                    .collect();
                RakuValue::Hash(
                    pairs
                        .into_iter()
                        .map(|(k, v)| (k, self.value_out(&v)))
                        .collect(),
                )
            }
            _ => {
                let type_name = crate::runtime::utils::got_type_name(&value);
                let raku = self
                    .interpreter
                    .call_method_with_values(value.clone(), "raku", Vec::new())
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                RakuValue::Other { type_name, raku }
            }
        }
    }
}

/// The interpreter value for an argument.
fn to_value(value: &RakuValue) -> Result<Value, Error> {
    Ok(match value {
        RakuValue::Nil => Value::NIL,
        RakuValue::Bool(b) => Value::truth(*b),
        RakuValue::Int(n) => Value::int(*n),
        RakuValue::BigInt(digits) => match digits.parse::<num_bigint::BigInt>() {
            Ok(n) => Value::from_bigint(n),
            Err(_) => return Err(argument_error(format!("not an integer: {digits}"))),
        },
        RakuValue::Num(n) => Value::num(*n),
        RakuValue::Rat {
            numerator,
            denominator,
        } => crate::value::make_rat(*numerator, *denominator),
        RakuValue::Str(s) => Value::str(s.clone()),
        RakuValue::List(items) => {
            Value::real_array(items.iter().map(to_value).collect::<Result<_, _>>()?)
        }
        RakuValue::Hash(map) => {
            let mut out = crate::value::ValueMap::default();
            for (k, v) in map {
                out.insert(k.clone(), to_value(v)?);
            }
            Value::hash(out)
        }
        RakuValue::Other { type_name, .. } => {
            return Err(argument_error(format!(
                "a {type_name} cannot be passed into Raku as a RakuValue::Other"
            )));
        }
    })
}

fn argument_error(message: String) -> Error {
    plain_error(ErrorKind::Runtime, message)
}

fn plain_error(kind: ErrorKind, message: String) -> Error {
    Error(Box::new(ErrorData {
        kind,
        message,
        type_name: None,
        line: None,
        column: None,
        output: Output::default(),
    }))
}
