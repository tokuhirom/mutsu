//! Native constructors: io temporal family (lifted from `dispatch_new_unallocated`).

use super::CtorCall;
use crate::runtime::native_methods::PROC_OPTIONS;
use crate::runtime::*;

impl Interpreter {
    /// `IO::CatHandle`.
    pub(super) fn ctor_io_cathandle(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
            self.build_io_cathandle(*class_name, &args)
    }

    /// `Date`.
    pub(super) fn ctor_date(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_key = c.class_key;
            // An augmented `multi method new` (MONKEY-TYPING) wins when
            // a candidate matches; a no-match falls back to the native
            // ctor (mirrors the user-new dispatch further below).
            if let Some(result) = self.try_augmented_builtin_new(class_key, &args)? {
                return Ok(result);
            }
            // Shared with the VM's native fast path.
            let args = self.date_ctor_args("Date", &args)?;
            crate::runtime::methods_object_native_ctors_temporal::build_native_date(&args)
    }

    /// `DateTime`.
    pub(super) fn ctor_datetime(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_key = c.class_key;
            if let Some(result) = self.try_augmented_builtin_new(class_key, &args)? {
                return Ok(result);
            }
            // Shared with the VM's native fast path.
            let args = self.date_ctor_args("DateTime", &args)?;
            crate::runtime::methods_object_native_ctors_temporal::build_native_datetime(&args)
    }

    /// `IO::Socket::INET`.
    pub(super) fn ctor_io_socket_inet(
        &mut self,
        _c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
            // Shared single implementation with the VM's native fast
            // path. The real bind/connect writes only VM-owned
            // `io_handles` state (same shape as the native `IO::Path.open`).
            self.dispatch_socket_inet_new(&args)
    }

    /// `IO::Socket::Async`: its class methods make the sockets.
    // Cost: O(1).
    pub(super) fn ctor_io_socket_async(
        &mut self,
        _c: &CtorCall<'_>,
        _args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        Err(RuntimeError::new(
            "Cannot create an asynchronous socket directly; please use\n\
             IO::Socket::Async.connect, IO::Socket::Async.listen,\n\
             IO::Socket::Async.udp, or IO::Socket::Async.bind-udp",
        ))
    }

    /// `Proc`: keeps the stream options (`:out`, `:bin`, `:enc`, ...) for the
    /// `.spawn` or `.shell` that starts the program. A pipe that was asked for
    /// is there from the start.
    // Cost: O(a), a = arguments.
    pub(super) fn ctor_proc(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if args.iter().any(|arg| !matches!(arg.view(), ValueView::Pair(..))) {
            return Err(crate::runtime::methods_object_dispatch_new::constructor_positional_error(
                c.class_name.as_str(),
            ));
        }
        self.require_named_encoding(&args)?;
        let given = |name: &str| given_named(&args, name);
        let mut attrs = proc_streams(&args);
        attrs.insert("os-error", Value::package(crate::sym!("Str")));
        attrs.insert("exitcode", given("exitcode").unwrap_or(Value::NIL));
        attrs.insert("signal", Value::package(crate::sym!("Any")));
        attrs.insert("pid", Value::NIL);
        let command = given("command").map(|command| crate::runtime::utils::value_to_list(&command));
        attrs.insert("command", Value::real_array(command.unwrap_or_default()));
        Ok(Value::make_instance(c.class_name, attrs))
    }

    /// Take the stream options (`:out`, `:merge`, `:enc`, ...) out of the
    /// arguments that construct an object of a class derived from `Proc`, and
    /// answer the attributes they make. `None` for any other class, and for one
    /// whose own `new` gets the arguments (`skip_user_new` says it does not).
    // Cost: O(1) for another class, else O(k), k = arguments.
    pub(in crate::runtime) fn take_proc_stream_options(
        &mut self,
        target: &Value,
        args: &mut Vec<Value>,
        skip_user_new: bool,
    ) -> Result<Option<AttrMap>, RuntimeError> {
        let class = match target.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return Ok(None),
        };
        if !self.types.has_class(class.as_str())
            || !self.native_ctor_plan(class).is_proc_subclass
            || (!skip_user_new && self.has_user_method(class.as_str(), "new"))
        {
            return Ok(None);
        }
        self.require_named_encoding(args)?;
        crate::runtime::native_methods::note_derived_proc();
        let streams = proc_streams(args);
        args.retain(|arg| !is_proc_stream_option(arg));
        Ok(Some(streams))
    }

    /// Give `instance`, an object of a class derived from `Proc`, its streams.
    // Cost: O(1), at most four attributes.
    pub(in crate::runtime) fn complete_proc_instance(instance: &Value, streams: Option<AttrMap>) {
        if let Some(streams) = streams
            && let ValueView::Instance { attributes, .. } = instance.view()
        {
            attributes.write_keys(streams.iter().map(|(key, value)| (*key, Some(value.clone()))).collect());
        }
    }

    /// `Proc::Async`.
    pub(super) fn ctor_proc_async(
        &mut self,
        c: &CtorCall<'_>,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let class_name = &c.class_name;
            // Shared single implementation with the VM's native fast
            // path (`try_native_builtin_construct`). Pure data assembly:
            // arg parsing + process-global supply ids + empty Supply
            // attributes. The process is only spawned later by `.start`.
            self.require_named_encoding(&args)?;
            crate::runtime::methods_object_native_ctors_io::build_native_proc_async_value(*class_name, &args)
    }
}

/// The last named argument `name` of `args`.
// Cost: O(k), k = arguments.
fn given_named(args: &[Value], name: &str) -> Option<Value> {
    args.iter().rev().find_map(|arg| match arg.view() {
        ValueView::Pair(key, value) if key == name => Some(value.deref_container()),
        _ => None,
    })
}

/// Whether `arg` is a named argument that says how a `Proc` runs its child.
// Cost: O(1).
fn is_proc_stream_option(arg: &Value) -> bool {
    matches!(arg.view(), ValueView::Pair(key, _)
        if matches!(key.as_str(), "in" | "out" | "err" | "bin" | "chomp" | "merge" | "enc" | "nl"))
}

/// The attributes the stream options among `args` make: `in`, `out` and `err`,
/// with a new pipe for each one asked for, and the options themselves.
// Cost: O(k), k = arguments.
fn proc_streams(args: &[Value]) -> AttrMap {
    let mut attrs = AttrMap::new();
    for stream in ["in", "out", "err"] {
        let is_new_pipe = given_named(args, stream).is_some_and(|value| {
            !matches!(value.view(), ValueView::Instance { .. }) && value.truthy()
        }) || (stream == "out" && given_named(args, "out").is_none()
            && given_named(args, "merge").is_some_and(|merge| merge.truthy()));
        attrs.insert(stream, if is_new_pipe {
            crate::runtime::builtins_system_proc::make_io_pipe_bin(Vec::new(), false)
        } else {
            Value::package(crate::sym!("IO::Pipe"))
        });
    }
    let options = args
        .iter()
        .filter(|arg| is_proc_stream_option(arg))
        .cloned()
        .collect();
    attrs.insert(PROC_OPTIONS, Value::array(options));
    attrs
}
