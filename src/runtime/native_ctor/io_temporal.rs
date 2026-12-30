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
        let given = |name: &str| {
            args.iter().rev().find_map(|arg| match arg.view() {
                ValueView::Pair(key, value) if key == name => Some(value.deref_container()),
                _ => None,
            })
        };
        let mut attrs = AttrMap::new();
        for stream in ["in", "out", "err"] {
            let is_new_pipe = given(stream).is_some_and(|value| {
                !matches!(value.view(), ValueView::Instance { .. }) && value.truthy()
            }) || (stream == "out" && given("out").is_none()
                && given("merge").is_some_and(|merge| merge.truthy()));
            attrs.insert(stream, if is_new_pipe {
                crate::runtime::builtins_system_proc::make_io_pipe_bin(Vec::new(), false)
            } else {
                Value::package(crate::sym!("IO::Pipe"))
            });
        }
        attrs.insert("os-error", Value::package(crate::sym!("Str")));
        attrs.insert("exitcode", given("exitcode").unwrap_or(Value::NIL));
        attrs.insert("signal", Value::package(crate::sym!("Any")));
        attrs.insert("pid", Value::NIL);
        let command = given("command").map(|command| crate::runtime::utils::value_to_list(&command));
        attrs.insert("command", Value::real_array(command.unwrap_or_default()));
        let options = args
            .iter()
            .filter(|arg| {
                matches!(arg.view(), ValueView::Pair(key, _)
                    if matches!(key.as_str(), "in" | "out" | "err" | "bin" | "chomp" | "merge" | "enc" | "nl"))
            })
            .cloned()
            .collect();
        attrs.insert(PROC_OPTIONS, Value::array(options));
        Ok(Value::make_instance(c.class_name, attrs))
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
