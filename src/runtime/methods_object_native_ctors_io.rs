use super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;

impl Interpreter {
    pub(crate) fn try_native_io_path_construct(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let cn_resolved = class_name.resolve();
        if !Self::is_io_path_lexical_class(&cn_resolved) {
            return None;
        }
        // SPEC-variant subclasses are registered (parent IO::Path) the first time
        // they are constructed, mirroring the interpreter's `dispatch_new`.
        if cn_resolved.starts_with("IO::Path::")
            && !self.types.registry().classes.contains_key(cn_resolved.as_str())
        {
            self.types.registry_mut().classes.insert(
                cn_resolved.to_string(),
                ClassDef {
                    parents: vec!["IO::Path".to_string()],
                    attributes: Default::default(),
                    native_methods: std::collections::HashSet::new(),
                    mro: [].into(),
                    attribute_types: HashMap::new(),
                    attribute_smileys: HashMap::new(),
                    attribute_built: HashMap::new(),
                    embedded_attributes: HashSet::new(),
                    wildcard_handles: Vec::new(),
                    class_level_attrs: ValueMap::default(),
                }
                .into(),
            );
        }
        Some(
            self.fetch_proxy_ctor_args(args)
                .and_then(|a| self.build_io_path_instance(class_name, &cn_resolved, &a)),
        )
    }

    /// Whether `value` is an object of a core class that is not `Cool` (a
    /// `Date`, a `Set`, a `Version`), which no `IO::Path.new` takes.
    // Cost: O(1) plus one type check for an instance.
    fn is_core_object_without_text(&mut self, value: &Value) -> bool {
        match value.descalarize().view() {
            ValueView::Set(..)
            | ValueView::Bag(..)
            | ValueView::Mix(..)
            | ValueView::Version { .. }
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            | ValueView::Capture { .. } => true,
            ValueView::Instance { class_name, .. } => {
                crate::core_type_names::contains(class_name.as_str().split('[').next().unwrap_or(""))
                    && !self.type_matches_value("Cool", value)
            }
            _ => Self::is_regex_like_value(value),
        }
    }

    /// Pure path-string assembly for an `IO::Path` family `.new(...)`: a
    /// positional path (or an `IO::Path` instance whose `path` is reused), or a
    /// `basename`/`dirname`/`volume` triple, joined with the SPEC-derived
    /// separator, plus optional `CWD`/`SPEC` attributes. Reads only the registry
    /// (`class_mro`, for the IO::Path-instance argument case) — no FS, no cwd, no
    /// env, no user code. The single authoritative impl shared by the interpreter's
    /// `dispatch_new` arm and the VM's `try_native_io_path_construct`.
    pub(crate) fn build_io_path_instance(
        &mut self,
        class_name: Symbol,
        cn_resolved: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut positional_path: Option<String> = None;
        let mut basename_part: Option<String> = None;
        let mut dirname_part: Option<String> = None;
        let mut volume_part: Option<String> = None;
        let mut cwd_attr: Option<String> = None;
        let mut spec_attr: Option<Value> = None;
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "CWD" => {
                    cwd_attr = Some(value.to_string_value());
                }
                ValueView::Pair(key, value) if key == "SPEC" => {
                    spec_attr = Some(value.deref_container().descalarize().clone());
                }
                ValueView::Pair(key, value) if key == "basename" => {
                    basename_part = Some(value.to_string_value());
                }
                ValueView::Pair(key, value) if key == "dirname" => {
                    dirname_part = Some(value.to_string_value());
                }
                ValueView::Pair(key, value) if key == "volume" => {
                    volume_part = Some(value.to_string_value());
                }
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } if positional_path.is_none()
                    && self
                        .types.class_mro(class_name.as_str())
                        .iter()
                        .any(|n| *n == crate::sym!("IO::Path")) =>
                {
                    positional_path = Some(
                        attributes
                            .as_map()
                            .get(crate::sym!("path"))
                            .map(|v| v.to_string_value())
                            .unwrap_or_default(),
                    );
                    if cwd_attr.is_none() {
                        cwd_attr = attributes.as_map().get(crate::sym!("cwd")).map(|v| v.to_string_value());
                    }
                }
                ValueView::Pair(_, _) => {}
                _ if positional_path.is_none() => {
                    Self::unhandled_failure_error(&arg.deref_container())?;
                    if arg.deref_container().is_nil()
                        || arg.deref_container().descalarize().is_package_value()
                        || crate::runtime::refused_argument::has_no_text(&arg.deref_container())
                        || self.is_core_object_without_text(&arg.deref_container())
                    {
                        return Err(crate::runtime::methods_signature_errors::builtin_type_no_match(
                            cn_resolved,
                            false,
                            "new",
                            args,
                        ));
                    }
                    if let ValueView::Rat(n, 0) | ValueView::FatRat(n, 0) = arg.deref_container().view()
                    {
                        return Err(RuntimeError::rational_to_str_divide_by_zero(Value::int(n)));
                    }
                    positional_path = Some(arg.to_string_value());
                }
                _ => {
                    return Err(crate::runtime::methods_signature_errors::builtin_type_no_match(
                        cn_resolved,
                        false,
                        "new",
                        args,
                    ));
                }
            }
        }
        // No candidate that takes `:SPEC` or `:CWD` admits another class.
        if let Some(spec) = &spec_attr
            && crate::runtime::SpecKind::of(spec).is_none()
            && !self.type_matches_value("IO::Spec", spec)
        {
            (spec_attr, cwd_attr) = (None, None);
        }
        let mut attrs = self.io_path_subclass_slots(class_name, cn_resolved);
        // Without a `:CWD` the path keeps the `$*CWD` it was made in.
        if let Some(cwd) = cwd_attr.or_else(|| self.get_dynamic_string("$*CWD")) {
            attrs.insert("cwd".to_string(), Value::str(cwd));
        }
        // A SPEC-variant class (`IO::Path::Win32`), or a user subclass of one,
        // fixes its SPEC (`IO::Spec::Win32`); the nearest variant in the MRO
        // decides.
        let variant = if cn_resolved.starts_with("IO::Path::") {
            Some(cn_resolved.to_string())
        } else {
            self.types.class_mro(cn_resolved)
                .iter()
                .map(|c| c.resolve())
                .find(|c| Self::is_io_path_spec_variant(c))
        };
        if let Some(variant) = variant {
            let spec_name = format!("IO::Spec::{}", variant.trim_start_matches("IO::Path::"));
            attrs.insert(
                "SPEC".to_string(),
                Value::package(Symbol::intern(&spec_name)),
            );
        } else if let Some(spec) = spec_attr {
            attrs.insert("SPEC".to_string(), spec);
        } else if let Some(spec) = self
            .env
            .get("$*SPEC")
            .or_else(|| self.env.get("*SPEC"))
            .map(Value::deref_container)
            .or_else(|| self.get_dynamic_var("*SPEC").ok())
        {
            // No explicit `:SPEC` — default to the dynamic `$*SPEC` (Raku:
            // `IO::Path.new('.').SPEC eqv $*SPEC`), so a `temp $*SPEC = ...`
            // override is honored by the constructor too.
            attrs.insert("SPEC".to_string(), spec);
        }
        let path = match (positional_path, basename_part) {
            (Some(positional), _) => positional,
            (None, Some(basename)) => {
                let volume = volume_part.unwrap_or_default();
                let dirname = dirname_part.unwrap_or_default();
                match self.join_by_user_spec(attrs.get("SPEC"), [&volume, &dirname, &basename]) {
                    Some(joined) => joined?,
                    None => crate::runtime::native_io::io_spec_lexical::join(
                        crate::runtime::SpecKind::of_attr(attrs.get("SPEC")),
                        &volume,
                        &dirname,
                        &basename,
                    ),
                }
            }
            (None, None) => String::new(),
        };
        if path.is_empty() {
            return Err(crate::runtime::io_env::empty_path_error());
        }
        if path.contains('\0') {
            return Err(crate::runtime::null_in_path());
        }
        attrs.insert("path".to_string(), Value::str(path));
        Ok(Value::make_instance(class_name, attrs))
    }




    pub(crate) fn try_native_builtin_construct(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let cn = class_name.resolve();
        // Pure-data constructors shared with the interpreter's `dispatch_new`
        // (`native_ctor`): one table, so the two paths cannot drift. A user
        // class that shares a builtin's name (`class Pair is Capture`, EEL's
        // `event Pair`) is not that builtin, as `dispatch_new` has it.
        if let Some(ctor) = super::native_ctor::lookup(&cn)
            && ctor.fast
            && !self.types.user_declared_classes.contains(&cn)
        {
            let call = super::native_ctor::CtorCall {
                class_name,
                class_key: &cn,
                base_class_name: &cn,
                type_args: &None,
            };
            return self.run_native_ctor(&ctor, &call, args.to_vec());
        }
        if let Some(result) = self.try_native_objat_subclass_construct(class_name, args) {
            return Some(result);
        }
        // A Buf/Blob spelling the table does not list (`Buf[uint16]`, ...).
        if crate::runtime::methods_object_native_ctors_buf_num::is_native_buf_constructible(&cn) {
            Some(self.build_native_buf_value(class_name, args))
        } else if cn == "Date" {
            Some(
                self.date_ctor_args("Date", args)
                    .and_then(|a| crate::runtime::methods_object_native_ctors_temporal::build_native_date(&a)),
            )
        } else if cn == "DateTime" {
            Some(
                self.date_ctor_args("DateTime", args)
                    .and_then(|a| crate::runtime::methods_object_native_ctors_temporal::build_native_datetime(&a)),
            )
        } else {
            None
        }
    }

    /// The class whose built-in class method `method` answers on the type
    /// object of `class`: a subclass of `Instant` makes plain `Instant`s.
    // Cost: O(1) unless the method is `from-posix`; then O(m), m = the MRO.
    pub(crate) fn class_method_owner(&mut self, class: Symbol, method: &str) -> Symbol {
        let instant = crate::sym!("Instant");
        if method == "from-posix"
            && class != instant
            && self.types.class_mro(class.as_str()).contains(&instant)
            && !self.has_user_method(class.as_str(), method)
        {
            return instant;
        }
        class
    }

    /// `Instant.from-posix-nanos(Int:D $nanos)` and `Duration`'s: that many
    /// nanoseconds. An `Instant` counts them in TAI, as rakudo does.
    // Cost: O(a), a = arguments.
    fn moment_of_nanos(class: Symbol, args: &[Value]) -> Result<Value, RuntimeError> {
        let given: Vec<&Value> = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .collect();
        let [nanos] = given.as_slice() else {
            return Err(super::methods_signature_errors::builtin_method_no_match(
                &Value::package(class),
                "from-posix-nanos",
                args,
            ));
        };
        let nanos = nanos.deref_container();
        if !matches!(
            nanos.view(),
            ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Bool(_)
        ) {
            let shown = super::utils::value_short_repr(&nanos);
            return Err(super::utils::typecheck_binding_parameter_with_hint(
                "$nanos", "Int", &nanos, &shown, None,
            ));
        }
        let nanos = crate::runtime::coerce_to_numeric(nanos);
        let seconds = crate::builtins::arith_div(nanos, Value::int(1_000_000_000))?;
        Ok(if class == crate::sym!("Duration") {
            crate::builtins::arith::make_duration_real(&seconds)
        } else {
            crate::builtins::arith::make_instant(seconds)
        })
    }

    /// VM-native dispatch for a built-in *class* method (a method on a type
    /// object other than `.new`) whose result is pure data assembly — no env /
    /// registry / user code. Currently `Instant.from-posix(secs)`, which maps a
    /// POSIX timestamp to TAI seconds and wraps it in an `Instant`. Returns
    /// `Some` when handled, else `None` so the caller falls through to the
    /// interpreter's class-method dispatch. The interpreter calls the same arm,
    /// so the two stay byte-identical. The method name is matched dash-
    /// insensitively (`from-posix` == `from_posix`), as the interpreter does.
    pub(crate) fn try_native_builtin_class_method(
        class_name: Symbol,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let cn = class_name.resolve();
        if method == "from-posix-nanos" && matches!(cn.as_ref(), "Instant" | "Duration") {
            return Some(Self::moment_of_nanos(class_name, args));
        }
        if cn == "Instant" && method.replace('-', "_") == "from_posix" {
            let given: Vec<&Value> = args
                .iter()
                .filter(|arg| !arg.is_string_pair_value())
                .collect();
            // The seconds are read with `floor`, which no undefined value but a
            // `Cool` that numifies has.
            if let [posix, ..] = given.as_slice()
                && let ValueView::Package(name) = posix.deref_container().view()
            {
                match name.as_str() {
                    "Mu" => {
                        return Some(Err(
                            super::methods_signature_errors::builtin_method_no_match(
                                &Value::package(class_name),
                                "from-posix",
                                args,
                            ),
                        ));
                    }
                    "Any" => {
                        return Some(Err(RuntimeError::meta_method_not_found("floor", "Any")));
                    }
                    number @ ("Int" | "Num" | "Rat" | "FatRat") => {
                        return Some(Err(RuntimeError::parameter_invalid_concreteness(
                            number, number, "floor", "self", true, true,
                        )));
                    }
                    _ => {}
                }
            }
            let (posix, prefer_leap_second) = match given.as_slice() {
                [posix] => ((*posix).clone(), false),
                [posix, prefer]
                    if matches!(prefer.deref_container().view(), ValueView::Bool(_)) =>
                {
                    ((*posix).clone(), prefer.truthy())
                }
                _ => {
                    return Some(Err(
                        super::methods_signature_errors::builtin_method_no_match(
                            &Value::package(class_name),
                            "from-posix",
                            args,
                        ),
                    ));
                }
            };
            // `Instant.from-posix("abc")` numifies its argument, so a string
            // that is no number dies with X::Str::Numeric (App::RaCoCo's
            // index reader relies on that to skip a bad timestamp).
            if let Err(err) = crate::runtime::utils::check_str_numeric(&posix) {
                return Some(Err(err));
            }
            // What is no `Cool` has no `floor`.
            if crate::runtime::refused_argument::has_no_text(&posix) || posix.is_quanthash() {
                let type_name = crate::value::what_type_name(&posix);
                return Some(Err(RuntimeError::meta_method_not_found("floor", &type_name)));
            }
            // The `floor` is read as a native integer, which that of a `Complex`
            // is not.
            if let ValueView::Num(seconds) = posix.deref_container().view()
                && !seconds.is_finite()
            {
                return Some(Err(RuntimeError::cannot_convert_number(seconds, "Int")));
            }
            if crate::runtime::count_argument::reads_as_complex(&posix) {
                return Some(Err(RuntimeError::new(
                    "This type cannot unbox to a native integer: P6opaque, Complex",
                )));
            }
            let mut attrs = HashMap::new();
            attrs.insert(
                "value".to_string(),
                crate::builtins::arith::posix_to_tai(&posix, prefer_leap_second),
            );
            return Some(Ok(Value::make_instance(crate::sym!("Instant"), attrs)));
        }
        None
    }

}

/// `IO::Path::Parts.new(\volume, \dirname, \basename)` — a small container for
/// the three parts of a path (also produced by `IO::Path.parts`). It is NOT an
/// `IO::Path` (unlike the auto-registered `IO::Path::*` spec subclasses), so it
/// must be constructed before `dispatch_new`'s `IO::Path::`-prefix rule routes
/// it into `build_io_path_instance`. The three parts are accepted positionally
/// (as the doc's signature) or by `:volume`/`:dirname`/`:basename` name.
pub(crate) fn build_io_path_parts_instance(args: &[Value]) -> Value {
    let mut positional: Vec<Value> = Vec::new();
    let (mut volume, mut dirname, mut basename) = (None, None, None);
    for arg in args {
        match arg.view() {
            ValueView::Pair(key, value) if key == "volume" => volume = Some(value.clone()),
            ValueView::Pair(key, value) if key == "dirname" => dirname = Some(value.clone()),
            ValueView::Pair(key, value) if key == "basename" => basename = Some(value.clone()),
            ValueView::Pair(_, _) => {}
            _ => positional.push(arg.clone()),
        }
    }
    let mut take = positional.into_iter();
    let pick = |slot: Option<Value>, next: Option<Value>| {
        slot.or(next).unwrap_or_else(|| Value::str_from(""))
    };
    let volume = pick(volume, take.next());
    let dirname = pick(dirname, take.next());
    let basename = pick(basename, take.next());
    let mut attrs = HashMap::new();
    attrs.insert("volume".to_string(), volume);
    attrs.insert("dirname".to_string(), dirname);
    attrs.insert("basename".to_string(), basename);
    Value::make_instance(crate::sym!("IO::Path::Parts"), attrs)
}

/// VM-native construction for a built-in type whose `.new(...)` is pure data
/// assembly (no env / registry / user code): `Buf`/`Blob` (byte overlay),
/// `utf8`/`utf16` (code units), `Uni` (codepoints), `Version`, `Duration`
/// (the one fallible builder — a bad string is `X::Str::Numeric`),
/// `StrDistance`, `Stash` and the empty-instance schedulers/handles. Returns
/// `Some` with the constructed value (or its error) when `class_name` is one
/// of these, else `None` so the caller falls through to the generic
/// constructor. The interpreter's `dispatch_new` arms call the same per-type
/// helpers, so the native path is byte-identical.
/// VM-native construction for `Proc::Async.new(@cmd, :w, :enc)`. Pure data
/// assembly: parse the positional command + `:w`/`:enc` flags, allocate three
/// fresh process-global supply ids (`next_supply_id`, a bare global counter),
/// and build empty stdout/stderr/merged `Supply` instances plus the
/// not-yet-started `Proc::Async` instance. No `&self` — the process is only
/// spawned later, by `.start`. The interpreter's `dispatch_new` arm delegates
/// here so the native VM fast path is byte-identical.
// Cost: O(a), a = command elements after slurpy flattening.
/// The size `Proc::Async.new(:pty(:rows(24), :cols(80)))` asks for; `None`
/// for `:!pty`. Anything else is rakudo's "`:pty` must be set as follows"
/// error.
// Cost: O(n), n = the pairs in the argument.
fn proc_async_pty_arg(
    value: &Value,
) -> Result<Option<crate::runtime::proc_pty::PtySize>, RuntimeError> {
    if matches!(value.view(), ValueView::Bool(false)) || value.is_nil() {
        return Ok(None);
    }
    let mut rows = None;
    let mut cols = None;
    if let ValueView::Array(items, ..) = value.view() {
        for item in items.iter() {
            let (key, v) = match item.view() {
                ValueView::Pair(key, v) => (key.to_string(), v),
                ValueView::ValuePair(key, v) => (key.to_string_value(), v),
                _ => continue,
            };
            let n = v.to_f64().clamp(0.0, f64::from(u16::MAX)) as u16;
            match key.as_str() {
                "rows" => rows = Some(n),
                "cols" => cols = Some(n),
                _ => {}
            }
        }
    }
    match (rows, cols) {
        (Some(rows), Some(cols)) => Ok(Some(crate::runtime::proc_pty::PtySize { rows, cols })),
        _ => Err(RuntimeError::new(
            ":pty must be set as follows: :pty(:cols(12), :rows(34))",
        )),
    }
}

pub(crate) fn build_native_proc_async_value(
    class_name: Symbol,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let mut positional = Vec::new();
    let mut w_flag = None;
    let mut enc = Value::str_from("utf-8");
    let mut pty: Option<crate::runtime::proc_pty::PtySize> = None;
    let mut translate_nl = Value::TRUE;
    let mut arg0 = None;
    let mut verbatim = Value::FALSE;
    for arg in args {
        match arg.view() {
            ValueView::Pair(key, value) if key == "w" => {
                w_flag = Some(value.truthy());
            }
            ValueView::Pair(key, value) if key == "enc" => {
                enc = Value::str(value.to_string_value());
            }
            ValueView::Pair(key, value) if key == "translate-nl" => {
                translate_nl = value.clone();
            }
            ValueView::Pair(key, value) if key == "arg0" => {
                arg0 = Some(Value::str(value.to_string_value()));
            }
            ValueView::Pair(key, value) if key == "win-verbatim-args" => {
                verbatim = Value::truth(value.truthy());
            }
            ValueView::Pair(key, value) if key == "pty" => {
                pty = proc_async_pty_arg(value)?;
            }
            // Rakudo's signature is `(*@args where .so, *%_)`: EVERY named
            // argument lands in the slurpy `*%_` and is absorbed, whether
            // or not `Proc::Async` knows it (`:r`, `:in`, a typo, ...). Only genuine positionals
            // become the command. Pushing an unrecognised named `Pair` into
            // `cmd` used to make it stringify as an argv element ("r\tTrue"),
            // so `Proc::Async.new(:r, 'echo', 'Raku')` tried to spawn a
            // program literally called `r\tTrue`.
            //
            // `ValueView::Pair` is the named-argument flavour (ADR-0021:
            // `OpCode::MakeNamedArg`); a data-minted pair written as a real
            // positional is a `ValuePair` and still becomes an argv element,
            // matching Rakudo (`Proc::Async.new("echo", ("x" => 1)).args`
            // keeps the pair).
            ValueView::Pair(..) => {}
            // The command is the slurpy `*@args`, so a List among the
            // positionals contributes its elements (`'-I' «~« @dirs`,
            // `|@cmd`, a Seq) exactly as it would bind to any `*@` param.
            _ => crate::runtime::types::flatten_into_slurpy(
                std::slice::from_ref(arg),
                &mut positional,
            ),
        }
    }
    // Proc::Async.new requires at least one positional command element
    // (the program to run). No command resolves to no candidate and must
    // throw X::Multi::NoMatch (roast .../multi-no-match.t).
    if positional.is_empty() {
        return Err(super::methods_signature_errors::builtin_method_no_match(
            &Value::package(class_name),
            "new",
            args,
        ));
    }
    let stdout_id = super::native_methods::next_supply_id();
    let stderr_id = super::native_methods::next_supply_id();
    let supply_id = super::native_methods::next_supply_id();
    let stdout_descriptor = SharedPromise::new();
    let stderr_descriptor = SharedPromise::new();
    // `proc_output` marks the supply as a Proc::Async output stream: a plain
    // `.tap`/`.act` on it is delivered exactly once, by the await/result-time
    // `replay_proc_taps`, never by the tap-time live-channel loop (which
    // would double-deliver — see the tap arm in native_supply_mut_methods).
    let mut stdout_supply_attrs = HashMap::new();
    stdout_supply_attrs.insert("values".to_string(), Value::array(Vec::new()));
    stdout_supply_attrs.insert("taps".to_string(), Value::array(Vec::new()));
    stdout_supply_attrs.insert("supply_id".to_string(), Value::int(stdout_id as i64));
    stdout_supply_attrs.insert("proc_output".to_string(), Value::TRUE);
    stdout_supply_attrs.insert("proc_pipe".to_string(), Value::TRUE);
    stdout_supply_attrs.insert("enc".to_string(), enc.clone());
    stdout_supply_attrs.insert(
        "native_descriptor_promise".to_string(),
        Value::promise(stdout_descriptor),
    );
    let mut stderr_supply_attrs = HashMap::new();
    stderr_supply_attrs.insert("values".to_string(), Value::array(Vec::new()));
    stderr_supply_attrs.insert("taps".to_string(), Value::array(Vec::new()));
    stderr_supply_attrs.insert("supply_id".to_string(), Value::int(stderr_id as i64));
    stderr_supply_attrs.insert("proc_output".to_string(), Value::TRUE);
    stderr_supply_attrs.insert("proc_pipe".to_string(), Value::TRUE);
    stderr_supply_attrs.insert("enc".to_string(), enc.clone());
    stderr_supply_attrs.insert(
        "native_descriptor_promise".to_string(),
        Value::promise(stderr_descriptor),
    );
    let mut merged_supply_attrs = HashMap::new();
    merged_supply_attrs.insert("values".to_string(), Value::array(Vec::new()));
    merged_supply_attrs.insert("taps".to_string(), Value::array(Vec::new()));
    merged_supply_attrs.insert("supply_id".to_string(), Value::int(supply_id as i64));
    merged_supply_attrs.insert("proc_output".to_string(), Value::TRUE);
    // The merged stream has stricter tap timing than `.stdout`/`.stderr`:
    // fetching it before `.start` is fine, but registering a tap after the
    // process has begun would lose output.  Keep its identity on every
    // derived Supply so registration can consult the lifecycle registry.
    merged_supply_attrs.insert("proc_async_merged".to_string(), Value::TRUE);

    let mut attrs = HashMap::new();
    attrs.insert("cmd".to_string(), Value::array(positional));
    attrs.insert("started".to_string(), Value::FALSE);
    attrs.insert("enc".to_string(), enc);
    attrs.insert("translate-nl".to_string(), translate_nl);
    if let Some(size) = pty {
        attrs.insert(
            crate::runtime::proc_pty::PTY_ROWS.to_string(),
            Value::int(i64::from(size.rows)),
        );
        attrs.insert(
            crate::runtime::proc_pty::PTY_COLS.to_string(),
            Value::int(i64::from(size.cols)),
        );
    }
    attrs.insert(
        "stdout".to_string(),
        Value::make_instance(
            Symbol::intern(crate::value::supply_class::PROC_ASYNC_PIPE),
            stdout_supply_attrs,
        ),
    );
    attrs.insert(
        "stderr".to_string(),
        Value::make_instance(
            Symbol::intern(crate::value::supply_class::PROC_ASYNC_PIPE),
            stderr_supply_attrs,
        ),
    );
    attrs.insert(
        "supply".to_string(),
        Value::make_instance(crate::sym!("Supply"), merged_supply_attrs),
    );
    // `.ready` must hand out the SAME promise that `.start` keeps, so it is
    // created here rather than lazily by the `ready` handler. A lazily
    // created one is stored through the handler's own copy of the instance
    // attributes, which is lost whenever `.ready` and `.start` do not run in
    // that order on the same thread: `start { await $p.ready }; await
    // $p.start` then awaited a promise nobody ever kept and deadlocked
    // (roast/S17-procasync/kill.t, whose child is a bare `sleep`).
    attrs.insert(
        "ready_promise".to_string(),
        Value::promise(SharedPromise::new()),
    );
    if let Some(w) = w_flag {
        attrs.insert("w".to_string(), Value::truth(w));
    }
    if let Some(name) = arg0 {
        attrs.insert("arg0".to_string(), name);
    }
    attrs.insert("win-verbatim-args".to_string(), verbatim);
    Ok(Value::make_instance(class_name, attrs))
}

/// Drop *named* arguments from a Hash/QuantHash constructor's argument list.
///
/// A bareword `key => value` argument is a named argument that `.new`
/// silently eats — it does NOT become an element (`Bag.new(a => 1).elems`
/// is 0, while `Bag.new("a" => 1).elems` is 1). mutsu keeps the
/// named/positional distinction in the value form: a named argument reaches
/// here un-containerized as a `Pair`, whereas a positional pair
/// literal (`(a => 1)`, `"a" => 1`) is a `ValuePair`, and pairs
/// flattened out of an array/variable remain inside their `Array`. So
/// dropping top-level `Pair`s strips exactly the named arguments
/// while preserving every positional pair.
pub(super) fn strip_named_pair_args(args: Vec<Value>) -> Vec<Value> {
    if args.iter().any(|a| a.is_string_pair_value()) {
        args.into_iter()
            .filter(|a| !a.is_string_pair_value())
            .collect()
    } else {
        args
    }
}
