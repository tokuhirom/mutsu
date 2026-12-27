use crate::compiled_lazy::RoutineBodySlot;
use super::*;
use crate::value::ValueMap;
use crate::value::ValueView;

impl Interpreter {
    /// Build a CallFrame Instance for the given depth.
    /// `callsite_line` is the line where `callframe()` was called (from hidden arg).
    pub(super) fn callframe_value(
        &self,
        depth: usize,
        callsite_line: Option<i64>,
        nblocks: usize,
    ) -> Option<Value> {
        self.callframe_value_in(depth, callsite_line, nblocks, true)
    }

    /// [`Self::callframe_value`]; `with_light_frames` also counts the frames of
    /// subs reached through the frameless light call paths
    /// ([`Self::effective_callframes`]). Only `callframe` wants them.
    pub(super) fn callframe_value_in(
        &self,
        depth: usize,
        callsite_line: Option<i64>,
        nblocks: usize,
        with_light_frames: bool,
    ) -> Option<Value> {
        let file = self.executing_source_file().unwrap_or_default();

        // Each enclosing `for` block introduces a Raku call frame between the
        // call site and its routine. The compiler counted them (`nblocks`); the
        // first `nblocks` levels are those block frames, and the routine/caller
        // stack begins at `depth - nblocks`.
        if depth < nblocks {
            return Some(self.block_frame_value(&file, callsite_line));
        }
        let depth = depth - nblocks;

        if depth == 0 {
            // Current frame: use current env, current file/line, current code
            let line = callsite_line.unwrap_or(0);
            let code = self.current_frame_code();
            let my_hash = self.build_lexical_hash(&self.env, None, self.current_package_sym());
            let mut attrs = ValueMap::default();
            attrs.insert("line".to_string(), Value::int(line));
            attrs.insert("file".to_string(), Value::str(crate::module_display_files::display_owned(file)));
            insert_callframe_code_attrs(&mut attrs, &code);
            attrs.insert("code".to_string(), code);
            attrs.insert("my".to_string(), my_hash);
            attrs.insert("inline".to_string(), Value::FALSE);
            attrs.insert("__depth".to_string(), Value::int(0));
            attrs.insert("annotations".to_string(), self.build_annotations(&attrs));
            return Some(Value::make_instance(crate::sym!("CallFrame"), attrs));
        }

        // depth >= 1: walk up the caller env stack
        let frames = if with_light_frames {
            self.effective_callframes()
        } else {
            std::borrow::Cow::Borrowed(self.callframe_stack.as_slice())
        };
        let stack_len = frames.len();
        if depth > stack_len {
            // One level past the outermost real frame is the synthetic "setting"
            // frame: raku always has an outer setting/bootstrap frame above the
            // unit's mainline. It reports line 1 (where control entered the
            // compilation unit) and a `Mu` code object. Anything deeper has no
            // call information and yields Mu (`None` here -> Nil at the caller).
            if depth == stack_len + 1 {
                // The setting frame sits above the *unit's* mainline, so it
                // reports the unit's file rather than the module a routine
                // deeper in the walk happened to be defined in.
                return Some(
                    self.setting_frame_value(&self.current_source_file().unwrap_or_default()),
                );
            }
            return None;
        }
        let entry = &frames[stack_len - depth];
        let code = entry
            .code
            .as_ref()
            .filter(|frame| !self.frame_code_is_another_routines(frame, entry))
            .map(|frame| self.code_frame_value(frame))
            .unwrap_or_else(|| self.routine_frame_code(entry));
        let env = self.caller_entry_env(entry);
        // `.my` is the frame's own lexpad, as in rakudo: an outer scope's
        // lexical is not visible through it (#21699).
        let own = self.calling_frame_local_names(entry).map(|names| {
            let mut names = names.to_vec();
            names.extend_from_slice(self.implicit_lexicals_of_frame(entry));
            names
        });
        let my_hash =
            self.build_lexical_hash_in(&env, Some(depth), entry.package, own.as_deref());
        let mut attrs = ValueMap::default();
        attrs.insert("line".to_string(), Value::int(entry.line));
        attrs.insert("file".to_string(), Value::str(crate::module_display_files::display_owned(entry.file.resolve())));
        insert_callframe_code_attrs(&mut attrs, &code);
        attrs.insert("code".to_string(), code);
        attrs.insert("my".to_string(), my_hash);
        attrs.insert("inline".to_string(), Value::FALSE);
        attrs.insert("__depth".to_string(), Value::int(depth as i64));
        attrs.insert("annotations".to_string(), self.build_annotations(&attrs));
        Some(Value::make_instance(crate::sym!("CallFrame"), attrs))
    }

    /// `callframe_stack`, with the light-call stubs rebuilt into entries
    /// ([`Self::callframes_with_light_stubs`]), plus an entry for every
    /// routine frame that a frameless light/fast call path pushed on
    /// `routine_stack` without recording a caller frame at all. The
    /// synthesized entry's line/file are the call site recorded on the routine
    /// frame; its lexicals are unavailable (empty env).
    // Cost: O(r * c + s * d), r = routine_stack depth, c = caller frames,
    // s = light stubs, d = env chain depth.
    fn effective_callframes(&self) -> std::borrow::Cow<'_, [CallFrameEntry]> {
        let entries = self.callframes_with_light_stubs();
        let claimed =
            |k: usize| entries.iter().any(|e| !e.eval_frame && e.routine_depth == k);
        let missing = |f: &RoutineFrame| {
            !f.is_block && !f.is_inlined_block && !f.name.is_empty()
        };
        if !self
            .routine_stack
            .iter()
            .enumerate()
            .any(|(k, f)| missing(f) && !claimed(k))
        {
            return entries;
        }
        let mut out = Vec::with_capacity(entries.len() + 4);
        let mut real = entries.iter().peekable();
        for k in 0..=self.routine_stack.len() {
            while let Some(e) = real.next_if(|e| e.routine_depth <= k) {
                out.push(e.clone());
            }
            if let Some(f) = self.routine_stack.get(k)
                && missing(f)
                && !claimed(k)
            {
                out.push(CallFrameEntry {
                    file: f.file.unwrap_or_else(|| crate::sym!("")),
                    line: f.line.map_or(0, i64::from),
                    code: None,
                    env: Env::new(),
                    package: f.package,
                    routine: k.checked_sub(1).and_then(|p| self.routine_stack.get(p)).copied(),
                    synthetic: false,
                    eval_frame: false,
                    routine_depth: k,
                    flushed: Vec::new(),
                    flushed_frame: None,
                    flush_deferred: false,
                });
            }
        }
        out.extend(real.cloned());
        std::borrow::Cow::Owned(out)
    }

    /// The definition of the frame-lexical routine (ADR-0113) `entry` stands
    /// for: one a block declares, which no name in the registry answers.
    // Cost: O(l), l = frame-lexical routines this interpreter has derived.
    fn frame_lexical_code(
        &self,
        entry: &CallFrameEntry,
    ) -> Option<&std::sync::Arc<crate::ast::FunctionDef>> {
        let frame = entry.routine.filter(|f| f.code != 0 && !f.is_block)?;
        self.lexicals
            .frame_lexical_routines
            .values()
            .find(|target| {
                target.name == frame.name
                    && std::sync::Arc::as_ptr(&target.cf.code) as usize == frame.code
            })?
            .def
            .as_ref()
    }

    /// Whether `frame` is not the code of the entry's routine: that routine ran
    /// without a code frame of its own and `frame` belongs to one around it, or
    /// `frame` is a lazy frame of a multi whose compiled body is not
    /// the one the entry's routine ran: a candidate dispatched from a proto
    /// with a block body runs inside the proto's code frame, so that frame
    /// names the proto while the routine record names the candidate. The
    /// routine record wins (#21662).
    // Cost: O(1) unless the frame is a lazy routine frame of a multi.
    fn frame_code_is_another_routines(&self, frame: &CodeFrame, entry: &CallFrameEntry) -> bool {
        let (CodeFrame::Lazy(l), Some(f)) = (frame, entry.routine) else {
            return false;
        };
        // Not every call path pushes a code frame, so the innermost one can
        // belong to a routine further out.
        f.code != 0
            && !f.is_block
            && std::sync::Arc::as_ptr(&l.cf.code) as usize != f.code
            && (l.name != f.name || self.has_multi_candidates_unindexed(l.name.as_str()))
    }

    /// `callframe_stack` with each light-call stub (ADR-7565) rebuilt into the
    /// entry it stands for, at its place among the full entries. A stub's env
    /// is recovered from the live chain (D2): walking newest to oldest, the
    /// probe is `self.env`, a full entry resets it to that entry's env, and a
    /// stub takes the probe's ancestor at its recorded chain depth, which is
    /// the caller's env object (or, past a `MAX_OVERLAY_DEPTH` flatten, an env
    /// that still reads through to every name it had).
    // Cost: O(c + s * d), c = entries, s = stubs, d = env chain depth; O(1)
    // when there are no stubs.
    fn callframes_with_light_stubs(&self) -> std::borrow::Cow<'_, [CallFrameEntry]> {
        let stubs = &self.callframe_stack.light;
        if stubs.is_empty() {
            return std::borrow::Cow::Borrowed(self.callframe_stack.as_slice());
        }
        let real = self.callframe_stack.as_slice();
        // Newest to oldest, so each stub's env can be recovered from the
        // probe of the frames above it.
        let mut rev: Vec<CallFrameEntry> = Vec::with_capacity(real.len() + stubs.len());
        let mut probe = self.env.clone();
        let mut next_real = real.len();
        for stub in stubs.iter().rev() {
            while next_real > stub.at {
                next_real -= 1;
                let entry = &real[next_real];
                probe = entry.env.clone();
                rev.push(entry.clone());
            }
            let env = probe.ancestor_at_depth(stub.env_depth).clone();
            probe = env.clone();
            rev.push(CallFrameEntry {
                file: stub.file,
                line: stub.line,
                code: stub.code.clone(),
                env,
                package: stub.package,
                routine: stub
                    .routine_depth
                    .checked_sub(1)
                    .and_then(|k| self.routine_stack.get(k))
                    .copied(),
                synthetic: false,
                eval_frame: false,
                routine_depth: stub.routine_depth,
                flushed: Vec::new(),
                flushed_frame: (stub.frame.0 != 0).then_some(stub.frame),
                flush_deferred: true,
            });
        }
        rev.extend(real[..next_real].iter().rev().cloned());
        rev.reverse();
        std::borrow::Cow::Owned(rev)
    }

    /// The code object for a frame whose entry carries no code: a method (its
    /// body pushes no code frame) or the unit's mainline (`<unit>`). Only
    /// name and package are known, which is what `.code.name` needs.
    // Cost: O(1).
    fn routine_frame_code(&self, entry: &CallFrameEntry) -> Value {
        if entry.synthetic {
            return Value::NIL;
        }
        let (package, name) = match entry.routine {
            Some(f) if !f.is_block && !f.name.is_empty() && f.name != crate::sym!("<unit>") => {
                (f.package, f.name)
            }
            Some(f) if f.is_block => return Value::NIL,
            // The unit's mainline is a `Block` named `<unit>` that starts at
            // line 1 of its file, as in Rakudo (REPL's `repl` builds its
            // header from `callframe(1).code.file` / `.line`).
            _ => {
                return bare_block_code(
                    crate::sym!("<unit>"),
                    Some(entry.file.resolve()),
                    Some(1),
                );
            }
        };
        if let Some(def) = self.frame_lexical_code(entry) {
            let value = self.sub_value_from_function_def((**def).clone());
            if let ValueView::Sub(data) = value.view() {
                // It closes over the scopes around the frame, not over those
                // of the code that asks.
                let mut data = (**data).clone();
                data.env = self.caller_entry_env(entry).flattened();
                return Value::sub_value(crate::gc::Gc::new(data));
            }
            return value;
        }
        // The registered routine of that name, when it is one with a body: a
        // frame reached through a frameless call path still names a routine
        // its caller can call (`callframe(1).code()(...)`, Self::Recursion).
        // A multi's frame keeps the name-only stand-in, since the name answers
        // the dispatcher, not the candidate that ran.
        let qualified = crate::qualified::qualified(package, name);
        // A frame of a multi, told apart by the code it ran: the proto's own
        // frame is the dispatcher, a candidate's frame is that candidate.
        if let Some(Some(f)) = entry.routine.map(|f| (f.code != 0).then_some(f))
            && self.has_multi_candidates_unindexed(name.as_str())
        {
            let short = name.resolve();
            let ran = |def: &crate::ast::FunctionDef| {
                def.compiled_fn()
                    .is_some_and(|cf| std::sync::Arc::as_ptr(&cf.code) as usize == f.code)
            };
            if self
                .resolve_proto_function_shared(&short)
                .is_some_and(|def| ran(&def))
            {
                let dispatcher = self.resolve_code_var_unshadowed(&short);
                if !dispatcher.is_nil() {
                    return dispatcher;
                }
            }
            if let Some(def) = self
                .resolve_all_multi_candidates(&short)
                .into_iter()
                .find(|def| ran(def))
            {
                let candidate = self.sub_value_from_function_def((*def).clone());
                if let ValueView::Sub(data) = candidate.view() {
                    let mut data = (**data).clone();
                    data.env
                        .insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
                    return Value::sub_value(crate::gc::Gc::new(data));
                }
            }
            // A candidate whose running copy no registered candidate shares:
            // still a `.multi` candidate of that name.
            let mut env = Env::new();
            env.insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
            return Value::make_sub(
                package,
                name,
                std::sync::Arc::new(Vec::new()),
                std::sync::Arc::new(Vec::new()),
                vec![],
                false,
                env,
            );
        }
        let registered = self.resolve_code_var_unshadowed(qualified.as_str());
        if let ValueView::Sub(data) = registered.view()
            && data.compiled_routine.is_some()
            && !self.has_multi_candidates_unindexed(qualified.as_str())
        {
            return registered;
        }
        Value::make_sub(
            package,
            name,
            std::sync::Arc::new(Vec::new()),
            std::sync::Arc::new(Vec::new()),
            vec![],
            false,
            Env::new(),
        )
    }

    /// Build a synthetic CallFrame for an enclosing `for` block. Its `code` is
    /// a defined `Block` (`.^name` -> `Block`, `~~ Routine` -> False), its
    /// line is the call site, and its lexicals come from the current env (the
    /// block body is inlined into the enclosing routine's scope in mutsu).
    fn block_frame_value(&self, file: &str, callsite_line: Option<i64>) -> Value {
        let code = block_frame_code();
        let my_hash = self.build_lexical_hash(&self.env, None, self.current_package_sym());
        let mut attrs = ValueMap::default();
        attrs.insert("line".to_string(), Value::int(callsite_line.unwrap_or(0)));
        attrs.insert("file".to_string(), Value::str(crate::module_display_files::display_owned(file.to_string())));
        // A block frame is not a routine: no name/package/subtype/sub.
        attrs.insert("subname".to_string(), Value::str(String::new()));
        attrs.insert("package".to_string(), Value::str(String::new()));
        attrs.insert("subtype".to_string(), Value::str(String::new()));
        attrs.insert("sub".to_string(), Value::NIL);
        attrs.insert("code".to_string(), code);
        attrs.insert("my".to_string(), my_hash);
        attrs.insert("inline".to_string(), Value::FALSE);
        attrs.insert("__depth".to_string(), Value::int(0));
        attrs.insert("annotations".to_string(), self.build_annotations(&attrs));
        Value::make_instance(crate::sym!("CallFrame"), attrs)
    }




    /// Build the synthetic "setting" CallFrame that sits above the mainline.
    /// Its `line` is 1 (the unit entry point), its `code` is the `Mu` type
    /// object, and its annotations mirror `line`/`file`.
    fn setting_frame_value(&self, file: &str) -> Value {
        let code = Value::package(crate::sym!("Mu"));
        let mut attrs = ValueMap::default();
        attrs.insert("line".to_string(), Value::int(1));
        attrs.insert("file".to_string(), Value::str(crate::module_display_files::display_owned(file.to_string())));
        insert_callframe_code_attrs(&mut attrs, &code);
        attrs.insert("code".to_string(), code);
        attrs.insert("my".to_string(), Value::hash(ValueMap::default()));
        attrs.insert("inline".to_string(), Value::FALSE);
        attrs.insert("__depth".to_string(), Value::int(1));
        attrs.insert("annotations".to_string(), self.build_annotations(&attrs));
        Value::make_instance(crate::sym!("CallFrame"), attrs)
    }


    /// The code object of the running routine for `callframe(0)`. A routine
    /// that pushed no code frame (a method, or one whose parameters are still
    /// being bound) is found by its routine record: the innermost code frame
    /// is then the caller's.
    // Cost: O(b), b = code frames, plus one routine lookup by name.
    fn current_frame_code(&self) -> Value {
        let code = self.current_routine_sub_value();
        let Some(frame) = self
            .routine_stack
            .last()
            .filter(|f| !f.is_block && !f.is_inlined_block && !f.name.is_empty())
        else {
            return code;
        };
        let names_frame = match code.view() {
            ValueView::Sub(data) => data.name == frame.name,
            ValueView::Mixin(inner, _) => {
                matches!(inner.view(), ValueView::Sub(data) if data.name == frame.name)
            }
            _ => false,
        };
        if names_frame {
            return code;
        }
        self.routine_frame_code(&CallFrameEntry {
            file: frame.file.unwrap_or_else(|| crate::sym!("")),
            line: 0,
            code: None,
            env: self.env.clone(),
            package: frame.package,
            routine: Some(*frame),
            synthetic: false,
            eval_frame: false,
            routine_depth: self.routine_stack.len(),
            flushed: Vec::new(),
            flushed_frame: None,
            flush_deferred: false,
        })
    }

    fn current_routine_sub_value(&self) -> Value {
        // Try to find the current routine as a Sub value from the block stack
        // (looking through a `Mixin` wrapper the same way as above).
        for frame in self.block_stack.iter().rev() {
            if frame.is_sub() {
                return self.code_frame_value(frame);
            }
        }
        // Fallback: look at the most recent callframe stack entry for the code
        if let Some(entry) = self.callframe_stack.last()
            && let Some(ref code) = entry.code
        {
            return self.code_frame_value(code);
        }
        Value::NIL
    }

    fn build_lexical_hash(
        &self,
        env: &Env,
        callframe_depth: Option<usize>,
        package: Symbol,
    ) -> Value {
        self.build_lexical_hash_in(env, callframe_depth, package, None)
    }

    /// [`Self::build_lexical_hash`]; with `own`, only those names, each read
    /// through `env`'s whole chain.
    // Cost: O(e) without `own`, e = entries of `env`'s own tier; O(o * d)
    // with it, o = own names, d = env chain depth.
    fn build_lexical_hash_in(
        &self,
        env: &Env,
        callframe_depth: Option<usize>,
        package: Symbol,
        own: Option<&[Symbol]>,
    ) -> Value {
        let mut hash = ValueMap::default();
        hash.insert("::?PACKAGE".to_string(), Value::package(package));
        let owned: Vec<(Symbol, Value)>;
        let entries: Box<dyn Iterator<Item = (&Symbol, &Value)>> = match own {
            Some(names) => {
                owned = names
                    .iter()
                    .filter_map(|sym| env.get_sym(*sym).map(|v| (*sym, v.clone())))
                    .collect();
                Box::new(owned.iter().map(|(k, v)| (k, v)))
            }
            None => Box::new(env.iter()),
        };
        for (k, v) in entries {
            // Skip internal keys and special variables
            if k.starts_with("__") || k.starts_with("?") || k.starts_with("*") || k.starts_with("=")
            {
                continue;
            }
            // Skip type names, enum values, and signal names
            k.with_str(|s| {
                if s.chars().next().is_some_and(|c| c.is_uppercase()) {
                    return;
                }
                // Add sigil prefix based on the env key convention:
                // - Keys starting with '@' or '%' already have sigils (array/hash vars)
                // - Other keys are scalar variables that need '$' prefix
                let sigiled = if s.starts_with('@') || s.starts_with('%') || s.starts_with('&') {
                    s.to_string()
                } else {
                    format!("${}", s)
                };
                hash.insert(sigiled, v.clone());
            });
        }
        // Store callframe depth so assignments can write back to the caller env
        if let Some(depth) = callframe_depth {
            hash.insert("__callframe_depth".to_string(), Value::int(depth as i64));
        }
        Value::hash(hash)
    }

    pub(crate) fn build_annotations(&self, attrs: &ValueMap) -> Value {
        let mut map = ValueMap::default();
        if let Some(file) = attrs.get("file") {
            map.insert("file".to_string(), file.clone());
        }
        if let Some(line) = attrs.get("line") {
            map.insert("line".to_string(), line.clone());
        }
        // raku's CallFrame.annotations is an immutable Map, not a mutable Hash.
        let mut data = crate::value::HashData::new(map);
        data.declared_type = Some("Map".to_string());
        Value::hash_with_data(crate::gc::Gc::new(data))
    }







}

/// A defined, empty `Block` standing in for the code object of a `for`
/// block frame (the real block body is inlined into the enclosing scope).
// Cost: O(1).
fn block_frame_code() -> Value {
    bare_block_code(crate::sym!(""), None, None)
}

/// A defined, empty `Block` named `name`, reporting `file`/`line` as its
/// `.file`/`.line`.
// Cost: O(1).
fn bare_block_code(name: Symbol, file: Option<String>, line: Option<u32>) -> Value {
    Value::sub_value(crate::gc::Gc::new(bare_block_sub_data(name, file, line)))
}

/// The `SubData` of [`bare_block_code`]: a body-less block named
/// `name`, with nothing captured.
// Cost: O(1).
pub(crate) fn bare_block_sub_data(
    name: Symbol,
    file: Option<String>,
    line: Option<u32>,
) -> crate::value::SubData {
    crate::value::SubData {
        fixtures: None,
        package: crate::sym!("GLOBAL"),
        name,
        params: std::sync::Arc::new(Vec::new()),
        param_defs: std::sync::Arc::new(Vec::new()),
        body: std::sync::Arc::new(Vec::new()),
        is_rw: false,
        is_raw: false,
        env: Env::new(),
        assumed_positional: Vec::new(),
        assumed_named: ValueMap::default(),
        id: crate::value::next_instance_id(),
        is_direct_code: false,
        is_rebuilt: false,
        loop_label: None,
        empty_sig: false,
        is_bare_block: true,
        compiled_code: None,
        compiled_fns: None,
        compiled_routine: None,
        is_decl_expr_thunk: false,
        source_line: line,
        source_file: file.as_deref().map(crate::symbol::Symbol::intern),
        owned_captures: Vec::new(),
        authoritative_captures: Vec::new(),
        own_cell_captures: Vec::new(),
        upvalues: Vec::new(),
        captured_fatal_mode: false,
        param_name_syms_cache: std::sync::OnceLock::new(),
        _state_scope_guard: None,
        captured_readonly: None,
        routine_cell: Default::default(),
        routine_ctx: Default::default(),
    }
}

/// Extract subname, package, subtype, and sub attributes from a code value
/// and insert them into the CallFrame attributes map.
fn insert_callframe_code_attrs(attrs: &mut ValueMap, code: &Value) {
    // A routine ever composed with a role (`.^mixin(Role)`, or a trait
    // handler's `$r does Role`) is a `Mixin` wrapping its `Sub` here, not
    // a bare `Sub` — see the routine composition cell (ADR-11827). Look
    // through it so such a routine still reports its name/package instead
    // of falling to the "no code" arm below.
    let sub_data = match code.view() {
        ValueView::Sub(sd) => Some(sd),
        ValueView::Mixin(inner, _) => match inner.as_ref().view() {
            ValueView::Sub(sd) => Some(sd),
            _ => None,
        },
        _ => None,
    };
    match sub_data {
        Some(sd) => {
            let name = sd.name.resolve();
            attrs.insert("subname".to_string(), Value::str(name));
            let pkg = sd.package.resolve();
            attrs.insert("package".to_string(), Value::str(pkg));
            attrs.insert("subtype".to_string(), Value::str("SubRoutine".to_string()));
            attrs.insert("sub".to_string(), code.clone());
        }
        None => {
            attrs.insert("subname".to_string(), Value::str(String::new()));
            attrs.insert("package".to_string(), Value::str(String::new()));
            attrs.insert("subtype".to_string(), Value::str(String::new()));
            attrs.insert("sub".to_string(), Value::NIL);
        }
    }
}

pub(super) fn seconds_from_value(val: Option<Value>) -> Option<f64> {
    val.and_then(|v| super::to_float_value(&v))
}

pub(super) fn duration_from_seconds(secs: Option<f64>) -> Duration {
    let secs = secs.unwrap_or(0.0).max(0.0);
    Duration::from_secs_f64(secs)
}

pub(super) fn hostname() -> String {
    env::var("HOSTNAME")
        .ok()
        .or_else(|| env::var("COMPUTERNAME").ok())
        .or_else(|| {
            Command::new("hostname")
                .output()
                .ok()
                .and_then(|output| String::from_utf8(output.stdout).ok())
                .map(|s| s.trim().to_string())
        })
        .unwrap_or_else(|| "localhost".to_string())
}

pub(super) fn resolve_host(name: &str) -> Vec<String> {
    format!("{}:0", name)
        .to_socket_addrs()
        .map(|addrs| {
            addrs
                .map(|addr| addr.ip().to_string())
                .filter(|ip| !ip.is_empty())
                .collect()
        })
        .unwrap_or_default()
}

pub(super) fn make_os_name_value(name: String, mut addresses: Vec<String>) -> Value {
    if addresses.is_empty() {
        addresses.push("127.0.0.1".to_string());
    }
    let mut info = ValueMap::default();
    info.insert("name".to_string(), Value::str(name));
    info.insert("addr".to_string(), Value::str(addresses[0].clone()));
    info.insert("aliases".to_string(), Value::array(Vec::new()));
    let addrs_values = addresses.into_iter().map(Value::str).collect();
    info.insert("addrs".to_string(), Value::array(addrs_values));
    Value::hash(info)
}

pub(super) fn get_login_name() -> Option<String> {
    env::var("LOGNAME")
        .ok()
        .or_else(|| env::var("USER").ok())
        .or_else(|| env::var("USERNAME").ok())
}

// Cost: O(1), one kill(2) syscall.
pub(super) fn send_signal(
    pid: i64,
    #[cfg_attr(not(all(unix, feature = "native")), allow(unused_variables))]
    signal: i64,
) -> bool {
    if pid == 0 {
        return false;
    }
    #[cfg(windows)]
    let pid_str = pid.to_string();
    #[cfg(all(unix, feature = "native"))]
    {
        let (Ok(pid), Ok(signal)) = (i32::try_from(pid), i32::try_from(signal)) else {
            return false;
        };
        // SAFETY: kill(2) takes two plain integers and touches no memory.
        unsafe { libc::kill(pid, signal) == 0 }
    }
    #[cfg(all(unix, not(feature = "native")))]
    {
        false
    }
    #[cfg(windows)]
    {
        let mut cmd = Command::new("taskkill");
        cmd.args(["/PID", &pid_str, "/F"]);
        cmd.status().map(|status| status.success()).unwrap_or(false)
    }
    #[cfg(not(any(unix, windows)))]
    {
        false
    }
}
