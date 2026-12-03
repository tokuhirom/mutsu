//! The `nqp::` ops whose implementations need the full `Interpreter` surface
//! (method re-dispatch, the NativeCall pointer layer, the class registry) and
//! therefore cannot live in the pure value table of [`super::nqp_ops`].
//!
//! These used to be ordinary arms of `Interpreter::call_function`'s builtin
//! `match`, which meant every `nqp::` call first walked the whole dispatch
//! chain — light-call caches, proto/multi candidate scans, the native-function
//! tables — before its name could be recognized. The `nqp::` namespace is
//! reserved and never carries a user routine, so that walk was always dead
//! work; it is now short-circuited at the VM's call opcode
//! (`dispatch_nqp_op`), and this module is where the interpreter-coupled half
//! of that dispatch lives.

use super::*;
use crate::runtime::nqp_op_ids::NqpOpTable;

impl Interpreter {
    /// The single entry point for every `nqp::` op, with `op` being the name
    /// **without** the `nqp::` prefix.
    ///
    /// Ordering mirrors the historical dispatch: the interpreter-coupled ops
    /// below were matched inside `call_function` (i.e. before the builtin
    /// fallback chain), and everything else falls through to the pure value
    /// table in `nqp_ops.rs`. An op neither knows stays a loud error rather
    /// than silently reaching a same-named Raku builtin with different
    /// semantics — `nqp::index` returns -1 where Raku's `index` returns Nil,
    /// and nqp code branches on exactly that.
    pub(crate) fn dispatch_nqp_op(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(result) = self.nqp_queue_op(op, args) {
            return result;
        }
        super::nqp_repr_check::check_operand_named(self, op, args)?;
        self.dispatch_nqp_op_unchecked(op, args)
    }

    /// [`Self::dispatch_nqp_op`] without the REPR check of its operand: for a
    /// caller that already holds the storage the op works on, such as the
    /// multi-dimensional ops walking a shaped array's rows.
    pub(crate) fn dispatch_nqp_op_unchecked(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let _region = crate::profile::enter(crate::profile::Region::Nqp);
        if let Some(result) = self.call_nqp_interpreter_op(op, args) {
            return result;
        }
        if let Some(result) = self.call_nqp_op_lexical(op, args) {
            return result;
        }
        if let Some(result) = self.call_nqp_op(op, args) {
            return result;
        }
        Err(RuntimeError::new(format!(
            "Unsupported nqp:: op: nqp::{op}"
        )))
    }

    /// [`Self::dispatch_nqp_op`] for a call site whose op was already resolved
    /// to a dense registry id at COMPILE time (`OpCode::NqpOp`).
    ///
    /// The registry records which of the chained tables claims the op, so
    /// this enters that one directly instead of walking the chain from the
    /// top: `nqp::ordat` lives in the fifth table and used to pay four failed
    /// `match op` walks — over 25, 72, 20 and 24 names — before reaching its
    /// own. Each table's `_` arm still falls through to the next, so entering
    /// mid-chain only skips walks that were going to decline.
    ///
    /// A registry entry tagged with the wrong table therefore cannot break an
    /// op, only slow it down: the tables after it decline too, and the `None`
    /// that falls out re-runs the full chain from the top.
    pub(crate) fn dispatch_nqp_op_by_id(
        &mut self,
        id: u16,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let _region = crate::profile::enter(crate::profile::Region::Nqp);
        let op = crate::runtime::nqp_op_ids::nqp_op_name(id);
        // A `ConcBlockingQueue` takes `push`/`shift`/`elems` (#11502), which
        // the REPR check would refuse for an object.
        if let Some(result) = self.nqp_queue_op(op, args) {
            return result;
        }
        super::nqp_repr_check::check_operand(self, id, args)?;
        let claimed = match crate::runtime::nqp_op_ids::nqp_op_table(id) {
            NqpOpTable::Builtin => self.call_nqp_interpreter_op(op, args),
            NqpOpTable::Value => self.call_nqp_op(op, args),
            NqpOpTable::Process => self.call_nqp_op_process(op, args),
            NqpOpTable::Text => self.call_nqp_op_text(op, args),
            NqpOpTable::Str => self.call_nqp_op_str(op, args),
            NqpOpTable::List => self.call_nqp_op_list(op, args),
            NqpOpTable::Native => self.call_nqp_op_native(op, args),
            NqpOpTable::P6 => self.call_nqp_op_p6(op, args),
            NqpOpTable::Sys => self.call_nqp_op_sys(op, args),
            NqpOpTable::Fs => self.call_nqp_op_fs(op, args),
            NqpOpTable::Decoder => self.call_nqp_op_decoder(op, args),
            NqpOpTable::Capture => self.call_nqp_op_capture(op, args),
            NqpOpTable::Sc => self.call_nqp_op_sc(op, args),
            NqpOpTable::Lexical => self.call_nqp_op_lexical(op, args),
        };
        match claimed {
            Some(result) => result,
            None => self.dispatch_nqp_op_unchecked(op, args),
        }
    }

    /// The interpreter-coupled `nqp::` ops. `None` means "not one of these" —
    /// the caller then tries the pure value table.
    fn call_nqp_interpreter_op(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        Some(match op {
            // The compiler object and the context ops a REPL is built on
            // (ADR-0122, runtime::repl_compiler); each costs what its method says.
            // Cost: O(1) after the first call.
            "getcomp" => self.nqp_getcomp(args),
            // Cost: O(n), n = chars of the language name.
            "bindcomp" => Ok(self.nqp_bindcomp(args)),
            // Cost: O(v), v = variables visible in the current frame.
            "ctx" => Ok(self.nqp_ctx()),
            // Cost: O(1).
            "ctxcaller" => Ok(self.nqp_ctxcaller(args)),
            // The caller skipping thunk frames: mutsu runs a thunk (a `where`,
            // a default) without a context of its own, so it is the caller.
            // Cost: O(1).
            "ctxcallerskipthunks" => Ok(self.nqp_ctxcaller(args)),
            // Cost: O(v), v = variables visible in the enclosing scope.
            "ctxouter" => self.nqp_ctxouter(args),
            // Cost: O(v), v = variables in the context.
            "ctxlexpad" => Ok(self.nqp_ctxlexpad(args)),
            // Cost: O(m), m = chars of the key (copied by to_string_value, then hashed); a non-Hash target adds an AT-KEY method dispatch.
            "atkey" => {
                let hash = args.first().cloned().unwrap_or(Value::NIL);
                let key = args.get(1).map(|v| v.to_string_value()).unwrap_or_default();
                match hash.view() {
                    // A Raku Hash's `$!storage` holds Scalar containers in
                    // Rakudo, so a present key reads as the value's shared
                    // cell (the twin of `atpos` on `$!reified`, #15106). A raw
                    // `VMHash` holds bare values and answers them as they are.
                    ValueView::Hash(map) if !map.bare_values && map.contains_key(&key) => {
                        if !map.storage_cells {
                            hash.promote_storage_cells();
                        }
                        Ok(map.get(&key).cloned().unwrap_or(Value::NIL))
                    }
                    ValueView::Hash(map) => Ok(map.get(&key).cloned().unwrap_or(Value::NIL)),
                    _ => {
                        let h = hash.clone();
                        self.call_method_with_values(h, "AT-KEY", vec![Value::str(key)])
                    }
                }
            }
            // Cost: O(1) (an IterationBuffer target's attribute lookup is a hash probe).
            "atpos" => {
                let list = args.first().cloned().unwrap_or(Value::NIL);
                let idx = args
                    .get(1)
                    .map(|v| match v.view() {
                        ValueView::Int(i) => i,
                        _ => crate::runtime::to_int(v),
                    })
                    .unwrap_or(0);
                if let Some(attrs) = crate::runtime::carray_ref::ref_attrs(&list) {
                    return Some(self.carray_ref_at(&attrs, idx));
                }
                // An Array's `$!reified` (its `IterationBuffer` view) holds
                // Scalar containers in Rakudo: a slot reads as the element's
                // container, the one `@a[$i].VAR` and `atposref` hand out, so a
                // bind to it writes through to the Array (#12698).
                // A slot bound to a bare value (`nqp::bindpos`, `BIND-POS`)
                // has no container, so it reads as that value.
                if list.is_iteration_buffer_view() {
                    if let Some(bare) = Self::reified_slot_bound_value(&list, idx) {
                        return Some(Ok(bare));
                    }
                    if let Some(cell) = Self::reified_slot_container(&list, idx) {
                        return Some(Ok(cell));
                    }
                }
                crate::runtime::nqp_backing::elem_at(&list, idx).map(|e| e.unwrap_or(Value::NIL))
            }
            // nqp::ordat($str, $pos): the codepoint of the grapheme at `$pos`
            // (its first codepoint in NFC; `str_prim::char_at`), -1 past the
            // end. Used by Text::Diff::Sift4's inner char-comparison loop, and
            // by JSON::Fast's `nom-ws`, which calls it once per character over
            // the WHOLE document -- so the position is resolved through the
            // string's cached grapheme index, never by re-collecting it.
            // nqp::ord($str) / nqp::ord($str, $pos) is the same op with the
            // position defaulting to 0 (MoarVM's `ord` / `ordat`).
            // Cost: O(1) amortized for a flat string, O(STRIDE) otherwise.
            "ord" | "ordat" => {
                let pos = args
                    .get(1)
                    .and_then(|v| match v.view() {
                        ValueView::Int(i) => Some(i),
                        _ => v.to_string_value().parse::<i64>().ok(),
                    })
                    .unwrap_or(0);
                Ok(Value::int(crate::builtins::str_prim::nqp_ordat(
                    args.first().unwrap_or(&Value::NIL),
                    pos,
                )))
            }
            // nqp::sha1($str): the SHA-1 digest of the string's UTF-8 encoding,
            // as 40 uppercase hex digits. Needed by two components mutsu ships:
            // the vendored zef (`Zef::Distribution.id` and the source-path
            // computation) and bundled OpenSSL's `dll-resource()`.
            // Cost: O(n), n = bytes of $s.
            "sha1" => {
                let s = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                Ok(Value::str(crate::builtins::sha1::sha1_hex_uppercase(
                    s.as_bytes(),
                )))
            }
            // nqp::gethostname(): the system hostname as a native str. Used by
            // Sys::Hostname's `hostname` sub (`nqp::gethostname.subst(...)`).
            // Cost: O(1) (one gethostname syscall).
            "gethostname" => Ok(Value::str(Self::hostname())),
            // nqp::gethllsym($hll, $name) / nqp::bindhllsym($hll, $name, $value):
            // MoarVM's per-HLL symbol table, a global name -> value registry
            // each high-level language (here just "default", NQP's own HLL)
            // populates for the others to read. Rakudo's core setting reaches
            // for it during BEGIN-time bootstrap -- e.g.
            // `nqp::gethllsym("default","SysConfig").rakudo-build-config<version>`
            // in `Rakudo::CORE::META` (issue #8775) -- to get at compiler
            // build info before any Raku-level class is composed. mutsu seeds
            // the one binding it needs (`bootstrap_hll_syms`) and otherwise
            // treats this as a genuinely general get/set pair backed by
            // [`LexicalState::hll_syms`](crate::runtime::lexical_state::LexicalState::hll_syms), not a special case for that one key.
            // Cost: O(m), m = chars of $hll + $name (copied into an owned key tuple, then hashed).
            "gethllsym" => {
                let hll = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                let name = args.get(1).map(|v| v.to_string_value()).unwrap_or_default();
                if hll == "Raku"
                    && matches!(name.as_str(), "Grammar" | "Actions")
                    && let Err(e) = self.ensure_raku_bases()
                {
                    return Some(Err(e));
                }
                if hll == "Raku"
                    && name == "DEPARSE"
                    && let Err(e) = self.ensure_deparse_class()
                {
                    return Some(Err(e));
                }
                Ok(self.get_hll_sym(&hll, &name))
            }
            // Cost: O(m), m = chars of $hll + $name (copied, then hashed).
            "bindhllsym" => {
                let hll = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                let name = args.get(1).map(|v| v.to_string_value()).unwrap_or_default();
                let value = args.get(2).cloned().unwrap_or(Value::NIL);
                self.set_hll_sym(hll, name, value.clone());
                Ok(value)
            }
            // nqp::getcurhllsym($name) / nqp::bindcurhllsym($name, $value): the
            // current HLL's symbol table, which is `Raku`'s -- the same table
            // `gethllsym("Raku", ...)` / `bindhllsym("Raku", ...)` reach.
            // Cost: O(m), m = chars of $name (copied, then hashed).
            "getcurhllsym" => {
                let name = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                Ok(self.get_hll_sym("Raku", &name))
            }
            // Cost: O(m), m = chars of $name (copied, then hashed).
            "bindcurhllsym" => {
                let name = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                let value = args.get(1).cloned().unwrap_or(Value::NIL);
                self.set_hll_sym("Raku".to_string(), name, value.clone());
                Ok(value)
            }
            // The types the HLL boxes a native int / num / str into.
            // Cost: O(1).
            "hllboxtype_i" => Ok(Value::package(Symbol::intern("Int"))),
            "hllboxtype_n" => Ok(Value::package(Symbol::intern("Num"))),
            "hllboxtype_s" => Ok(Value::package(Symbol::intern("Str"))),
            // The HLL's list and hash types: the `BOOTArray` / `BOOTHash` VM
            // types `nqp::list` / `nqp::hash` build (ADR-12666), as Rakudo
            // answers them.
            // Cost: O(1).
            "hlllist" => Ok(Value::package(Symbol::intern("BOOTArray"))),
            "hllhash" => Ok(Value::package(Symbol::intern("BOOTHash"))),
            // nqp::sethllconfig($hll, $config): configure an HLL's boxing and
            // error-reporting hooks. mutsu's boxing is fixed (the types above),
            // so the configuration has nothing to change; answers null, as
            // Rakudo does.
            // Cost: O(1).
            "sethllconfig" => Ok(Value::NIL),
            // nqp::usecompileehllconfig() / nqp::usecompilerhllconfig(): switch
            // the compilation unit between the compilee's and the compiler's
            // HLL config while a compiler runs. mutsu has one HLL config, so
            // there is nothing to switch; answers null.
            // Cost: O(1).
            "usecompileehllconfig" | "usecompilerhllconfig" => Ok(Value::NIL),
            // nqp::force_gc() — collect now; answers null. The same collect
            // `$*VM.request-garbage-collection` runs.
            // Cost: as `Interpreter::request_garbage_collection`.
            "force_gc" => self.request_garbage_collection().map(|()| Value::NIL),
            // nqp::getlexdyn($name): resolve a dynamic variable by a
            // runtime-computed name, the same way a compiled `%*NAME`/`$*NAME`
            // read would (`get_env_with_main_alias` is the chokepoint every
            // ordinary dynamic read — base-tier, user-declared, or lazily
            // materialized via `lazy_magic_dynamic_var` — already goes
            // through). This is genuinely generic, not a special case for one
            // name: NQP code reaches for it to read a dynamic whose name it
            // only has as a string, `%*COMPILING` (Rakudo::Options, issue
            // #8572) chief among them in the wild.
            //
            // MoarVM starts the search at the *caller* of the running frame,
            // so `nqp::getlexdyn('$*x')` ahead of the frame's own `my $*x`
            // reads the caller's binding, not the frame's still-unset one
            // (bound from the scope's entry since #19174). When the running
            // frame binds the name, the search resumes above the frame: the
            // callers' tiers of the env chain, then the recorded caller frames
            // (as `vm_dynamic_stash` resolves `DYNAMIC::<$*x>`), else null (#19184).
            // Cost: O(m + s), m = chars of $name, s = scope-chain depth walked by get_env_with_main_alias
            // (or the chain tiers and caller frames walked above the frame).
            "getlexdyn" => {
                let name = args
                    .first()
                    .map(|v| v.to_string_value())
                    .unwrap_or_default();
                let sym = crate::symbol::Symbol::intern(&name);
                if self.env().get_sym_in_frame(sym).is_some() {
                    let env = self.env();
                    let above = env
                        .get_sym_above_frame(sym)
                        .or_else(|| self.caller_frame_binding(sym))
                        .map(Value::deref_container);
                    return Some(Ok(above.unwrap_or(Value::NIL)));
                }
                // An unbound name answers null, as on MoarVM: NQP code tests a
                // dynamic for presence with `nqp::isnull(nqp::getlexdyn(...))`
                // (`RakuAST::Deparse` reads `@*HEREDOCS` that way).
                Ok(self.get_env_with_main_alias(&name).unwrap_or(Value::NIL))
            }
            // nqp::bindattr($obj, Type, '$!attr', value): write an attribute
            // cell directly, bypassing accessors (roast's Test::Compile uses it
            // to install a precomp repository into a CUR::FileSystem instance).
            // The typed variants coerce first: an nqp `int`/`num`/`str`
            // attribute holds a native value, and code that reads it back with
            // `getattr_i` expects one.
            // Cost: O(1); O(e) for a '$!reified'/'$!storage' bind, e = elements copied from the storage;
            // O(f) on a RakuAST node, f = its fields.
            // MoarVM: O(1) -- see #9134.
            "bindattr" | "bindattr_i" | "bindattr_n" | "bindattr_s" => {
                let obj = args.first().cloned().unwrap_or(Value::NIL);
                let attr = args
                    .get(2)
                    .map(|v| v.string_value_cow())
                    .unwrap_or_default();
                let raw = args.get(3).cloned().unwrap_or(Value::NIL);
                let val = super::nqp_attr::NqpAttrConv::of_op(op).bind(raw);
                if let Some(done) = self.nqp_code_do_attr(&obj, &attr, Some(&val)) {
                    return Some(done);
                }
                // A Match's `$!made` is what `make` writes (rakudo's `make` is
                // this bind; EEL's own `&make` spells it out, #16888).
                if attr == "$!made"
                    && let Some(made) =
                        self.match_make(&crate::runtime::types::unwrap_varref_value(obj.clone()), &val)
                {
                    return Some(Ok(made));
                }
                match Self::nqp_bindattr_value(op, &obj, &attr, val.clone()) {
                    Ok(()) => Ok(val),
                    Err(e) => Err(e),
                }
            }
            // nqp::decont($x): strip the container off a value. Raku's `.item`
            // twin at the nqp level; the ops below take their argument through
            // it, so a `$`-variable argument does not arrive as a Scalar.
            // Cost: O(1).
            // An aliasing element cell (`%h.values[0]`, a `.pairs` value)
            // is a container too: the result is the object it holds, so
            // `nqp::decont(.value) =:= SENTINEL` compares objects (#18812).
            "decont" => Ok(crate::runtime::types::unwrap_varref_value(
                args.first().cloned().unwrap_or(Value::NIL),
            )
            .deref_container()),
            // nqp::ifnull($a, $b): `$a` unless it is the native null sentinel,
            // else `$b`. mutsu has no separate native-null representation from
            // `Nil`, so a Nil/absent `$a` is treated as null -- the same
            // simplification `getpayload` below relies on to make its "no
            // native payload" case compose correctly with this op (the pattern
            // `nqp::ifnull(nqp::getpayload($ex), $ex)`, from Rakudo's core
            // `X::Wrapper` role, needs exactly this fallback-to-`$ex` behavior).
            // Cost: O(1).
            "ifnull" => Ok({
                let a = args.first().cloned().unwrap_or(Value::NIL);
                if a.is_nil() {
                    args.get(1).cloned().unwrap_or(Value::NIL)
                } else {
                    a
                }
            }),
            // nqp::unbox_i($x): the native integer inside a boxed value. A
            // NativeCall `Pointer` unboxes to its address, which is what makes
            // pointer arithmetic expressible — `NativeHelpers::Pointer` builds
            // `.add`/`.succ`/`.pred` out of exactly that.
            // Cost: O(1).
            "unbox_i" => {
                let v = crate::runtime::types::unwrap_varref_value(
                    args.first().cloned().unwrap_or(Value::NIL),
                )
                .deref_container();
                if let Some(e) = crate::runtime::box_native::unbox_type_object_error(&v, "an int") {
                    return Some(Err(e));
                }
                // An object that boxes its value in an `is box_target`
                // attribute unboxes that attribute.
                // So does a boxed `is Int` subclass instance, its payload.
                let v = self.unbox_native_through(&v).unwrap_or(v);
                if matches!(v.view(), ValueView::Int(_) | ValueView::BigInt(_)) {
                    return Some(Ok(Value::int(crate::runtime::to_int(&v))));
                }
                // An enum member with an integer value is an `Int` (`enum E
                // <A B C D>; nqp::unbox_i(D)` is 3, as `unbox_u` already says):
                // `CArray[int32].new: FFTW_REDFT00, ...` stored 0 for it, which
                // made Math::FFT::Libfftw3 plan the wrong r2r transform (#17077).
                if let ValueView::Enum {
                    value: crate::value::EnumValue::Int(n),
                    ..
                } = v.view()
                {
                    return Some(Ok(Value::int(*n)));
                }
                // Only an address-bearing object (a Pointer, a CArray, a Buf)
                // unboxes to an int; a Str, Num, Bool or Failure is a
                // different REPR and MoarVM refuses it (#16420).
                if crate::runtime::nativecall::is_non_address_value(&v) {
                    return Some(Err(RuntimeError::new(format!(
                        "This type cannot unbox to a native integer: P6opaque, {}",
                        crate::value::type_name::value_type_name(&v)
                    ))));
                }
                Ok(Value::int(
                    crate::runtime::nativecall::value_c_address(&v) as i64
                ))
            }
            // nqp::box_i($i, Type): the inverse. A `Pointer`/`Pointer[T]` target
            // yields a pointer at that address (`Pointer.new(0)` is a legitimate
            // defined value, so a zero address stays defined). A user subclass
            // of Int is boxed by `box_native_into_class` into an instance
            // carrying the native payload, so that `nqp::istype` and value
            // coercion still see the requested type; plain Int targets remain
            // the immediate scalar below.
            // Cost: O(d), d = MRO length of the target type (class_mro, cached Arc); O(1) for a Pointer/Int target.
            "box_i" => {
                let n = args.first().map(crate::runtime::to_int).unwrap_or(0);
                // A class that boxes into an `is box_target` attribute.
                if let Some(boxed) = self.box_native_into_class(args.get(1), Value::int(n)) {
                    return Some(boxed);
                }
                // A CPointer-REPR class, or a mixin of one (upstream's
                // `Pointer[T]`), boxes the address as an instance of *that*
                // type, as MoarVM's CPointer REPR does: upstream NativeCall's
                // `Pointer.new($addr)` is `nqp::box_i($addr, ::?CLASS)`.
                if let Some(ty) = args.get(1)
                    && let Some(boxed) = self.native_object_of_type(ty, n as usize)
                {
                    return Some(boxed);
                }
                Ok(Value::int(n))
            }
            // nqp::create($type): allocate with no constructor run (see
            // `nqp_create.rs`).
            // Cost: O(a), a = attributes of the class (the cached slot template is copied).
            "create" => self.nqp_create(args.first().cloned().unwrap_or(Value::NIL)),

            // nqp::getattr($obj, $class, '$!name') and the typed reads —
            // straight attribute access, with the class operand ignored
            // because mutsu stores one flat attribute map per instance rather
            // than a per-class slot table. (A private attribute of the same
            // name in two classes of one hierarchy would therefore collide;
            // that is the same limitation `$!name` access already has.)
            // Cost: O(1); getattr_s adds O(n), n = chars of the value; O(f) on a RakuAST node, f = its fields.
            "getattr" | "getattr_i" | "getattr_n" | "getattr_s" => {
                let nil = Value::NIL;
                let obj = args.first().unwrap_or(&nil);
                let name = args
                    .get(2)
                    .map(|v| v.string_value_cow())
                    .unwrap_or_default();
                if let Some(body) = self.nqp_code_do_attr(obj, &name, None) {
                    return Some(
                        body.map(|b| super::nqp_attr::NqpAttrConv::of_op(op).read(Some(b))),
                    );
                }
                let value = Self::nqp_attr_value(obj, &name);
                Ok(super::nqp_attr::NqpAttrConv::of_op(op).read(value))
            }
            // nqp::attrinited($obj, $class, '$!name'): whether the attribute
            // holds something a store or a read put there, rather than only
            // the seed construction gave it (ADR-0121 D4).
            // Cost: O(1).
            "attrinited" => {
                let nil = Value::NIL;
                let obj = args.first().unwrap_or(&nil);
                let name = args
                    .get(2)
                    .map(|v| v.string_value_cow())
                    .unwrap_or_default();
                Ok(Value::int(i64::from(Self::nqp_attr_inited(
                    obj,
                    args.get(1),
                    &name,
                ))))
            }
            // nqp::setelems($buf, $n): resize a buffer to `$n` elements, the
            // extra ones zero. `NativeHelpers::Blob`'s `blob-allocate` is
            // `blob.new` followed by this, so a `Buf` out-parameter of a native
            // call is allocated through it.
            // Cost: O(e + n) for a Buf/Blob (all elements decoded and re-encoded), e = old elements, n = new size;
            // O(|n - e|) amortized for an array.
            "setelems" => {
                let target = crate::runtime::types::unwrap_varref_value(
                    args.first().cloned().unwrap_or(Value::NIL),
                );
                let n = args.get(1).map(crate::runtime::to_int).unwrap_or(0).max(0) as usize;
                if let ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } = target.view()
                    && crate::runtime::utils::is_buf_or_blob_class(&class_name.resolve())
                {
                    let resized = crate::value::value_buf::with_buf_elems_mut(&attributes, |e| {
                        e.resize(n, Value::int(0))
                    });
                    if resized.is_none() {
                        // A `Blob` type object carries no storage at all; give
                        // it some rather than silently answering an empty one.
                        let mut map = attributes.to_map();
                        crate::value::value_buf::set_buf_elems(
                            &mut map,
                            class_name,
                            vec![Value::int(0); n],
                        );
                        attributes.commit_attrs(map);
                    }
                    return Some(Ok(target.clone()));
                }
                // An array target: resize its items in place. The growth
                // slots follow the array's own element type (#9235): an
                // `nqp::list_i`/`_n`/`_s` grows with its native zero, a native
                // `array[T]` with 0 (CBOR::Simple presizes `array[num32].new`
                // this way), and an object `nqp::list` with null. An
                // `IterationBuffer` resizes its element array the same way
                // (ParaSeq's `nqp::setelems($output, 0)` empties one).
                if crate::runtime::nqp_backing::with_uni_codes_mut(&target, |codes| codes.resize(n))
                    .is_some()
                {
                    return Some(Ok(target.clone()));
                }
                let backing = crate::runtime::nqp_backing::nqp_backing_array(&target);
                if let Some(ValueView::Array(items, _)) = backing.as_ref().map(Value::view) {
                    crate::runtime::nqp_backing::setelems_items(&items, n);
                    return Some(Ok(target.clone()));
                }
                Ok(target)
            }
            _ => return self.call_nqp_op_exception(op, args),
        })
    }

    /// Write one attribute cell directly, bypassing accessors — the shared
    /// body of `nqp::bindattr` and `nqp::p6bindattrinvres`, which differ only
    /// in what they hand back.
    ///
    /// A container target is the interesting case: rakudo's List and Map keep
    /// their elements in a separate storage object that nqp code installs
    /// through `'$!reified'` / `'$!storage'`, and mutsu has no such wrapper —
    /// see [`Interpreter::nqp_bind_container_storage`], which unifies the two
    /// stores instead.
    pub(crate) fn nqp_bindattr_value(
        op: &str,
        obj: &Value,
        attr: &str,
        val: Value,
    ) -> Result<(), RuntimeError> {
        let attr_key = attr
            .trim_start_matches(['$', '@', '%', '&'])
            .trim_start_matches(['!', '.']);
        if attr_key.is_empty() {
            return Err(RuntimeError::new(format!(
                "nqp::{op}: empty attribute name"
            )));
        }
        // A RakuAST node's attribute is its model field, bound in place for
        // every holder of the node (#17327).
        if crate::runtime::types::unwrap_varref_value(obj.clone())
            .rakuast_bind_attribute(attr, val.clone())
        {
            return Ok(());
        }
        if attr_key == "descriptor" && Self::has_container_descriptor(obj) {
            return Self::nqp_bind_container_descriptor(obj, &val);
        }
        if Self::nqp_bind_container_storage(attr_key, obj, &val) {
            return Ok(());
        }
        if Self::capture_storage_bind(obj, attr_key, &val) {
            return Ok(());
        }
        let is_pair = matches!(obj.view(), ValueView::Pair(..));
        let is_value_pair = matches!(obj.view(), ValueView::ValuePair(..));
        if (is_pair || is_value_pair) && matches!(attr_key, "key" | "value") {
            obj.with_pair_inplace(|data| {
                if attr_key == "key" {
                    data.key = if is_pair {
                        crate::value::PairKey::String(val.to_string_value())
                    } else {
                        crate::value::PairKey::Value(val)
                    };
                } else {
                    data.value = val;
                }
            });
            return Ok(());
        }
        match obj.view() {
            ValueView::Instance { attributes, .. } => {
                // A Proxy or a cell is the attribute's container, so it
                // replaces the slot (a bind); anything else is stored through a
                // `:=`-bound cell the slot already holds.
                if Self::is_non_mirrorable_attr_value(&val) {
                    attributes.bind_attr_replace(attr_key, val);
                } else {
                    attributes.bind_attr_through(attr_key, val);
                }
            }
            ValueView::Proxy {
                subclass: Some((_, attributes)),
                ..
            } => {
                attributes.bind_attr_through(attr_key, val);
            }
            // A role attribute lives in the mixin's role cell; anything else
            // is the inner value's (see `nqp_attr_value`).
            // A Block's phaser table bound on a code object with a role mixed
            // in (`block_phaser_table`).
            ValueView::Mixin(..)
                if attr == "$!phasers" && Self::bind_block_phaser_table(obj, val.clone()) => {}
            ValueView::Mixin(inner, mixins)
                if !mixins.set_role_attribute_by_name(attr_key, val.clone()) =>
            {
                return Self::nqp_bindattr_value(op, inner, attr, val);
            }
            _ => {}
        }
        Ok(())
    }

    /// The value slot `idx` of an `IterationBuffer` view was bound to, when it
    /// holds no container: a bare value bound into an element sits in a
    /// read-only holder cell ([`Value::bound_element`]), which is no Scalar.
    /// `None` for any other slot.
    // Cost: O(1).
    fn reified_slot_bound_value(view: &Value, idx: i64) -> Option<Value> {
        let elem = crate::runtime::nqp_backing::elem_at(view, idx).ok()??;
        match elem.view() {
            ValueView::ContainerRef(cell)
                if cell.readonly_kind() == Some(crate::ast::ReadonlyKind::Immutable) =>
            {
                Some(cell.load())
            }
            _ => None,
        }
    }

    /// The container of slot `idx` of an Array's `$!reified` view; `None`
    /// past the end or for a hole, which read as the op's plain answer.
    // Cost: O(1) (the slot is promoted to a shared cell once).
    fn reified_slot_container(view: &Value, idx: i64) -> Option<Value> {
        // A buffer of bare values hands out no container (#20121).
        if let ValueView::Array(data, _) = view.view()
            && data.bare_slots.load(std::sync::atomic::Ordering::Relaxed)
        {
            return None;
        }
        let len = Self::nqp_elems_len_of(view)?;
        let i = crate::runtime::nqp_backing::resolve_index(idx, len).ok()?;
        if i >= len || Self::nqp_elem_at(view, i).is_none_or(|e| e.is_nil()) {
            return None;
        }
        view.array_slot_ref(i, true)
            .filter(|cell| matches!(cell.view(), ValueView::ContainerRef(_)))
    }

    /// The bare attribute name of an nqp `'$!name'` operand. nqp always spells
    /// the twigil; mutsu's instance maps are keyed by the bare name, so a
    /// lookup tries the bare name first and then the operand as written (an
    /// attribute declared `@!items` is asked for as `'@!items'` and stored as
    /// `items`). An operand with no twigil is its own bare name.
    pub(super) fn nqp_attr_bare(name: &str) -> &str {
        name.strip_prefix("$!")
            .or_else(|| name.strip_prefix("@!"))
            .or_else(|| name.strip_prefix("%!"))
            .or_else(|| name.strip_prefix("&!"))
            .unwrap_or(name)
    }

    /// `nqp::attrinited`. An instance's attribute is resolved the way a
    /// `$!name` access in a method of `class` resolves it (the class-qualified
    /// private key first, then the bare and sigil-prefixed keys) and answers
    /// from its slot's seed bit ([`crate::value::AttrMap::is_inited`]). Any
    /// other receiver has no seeded slots: an attribute `nqp::getattr` can
    /// read counts as initialized.
    // Cost: O(1), a few attribute-map probes.
    pub(super) fn nqp_attr_inited(obj: &Value, class: Option<&Value>, name: &str) -> bool {
        let Some(attributes) = Self::self_instance_attrs(obj) else {
            return Self::nqp_attr_value(obj, name).is_some();
        };
        let bare_str = Self::nqp_attr_bare(name);
        let sigil = crate::value::attr_twigil_sigil(name).unwrap_or('$');
        let owner = class.and_then(|c| match c.view() {
            ValueView::Package(sym) => Some(sym),
            _ => None,
        });
        let map = attributes.as_map();
        let key = Symbol::lookup(bare_str)
            .and_then(|bare| Self::attr_key_in_map(owner, bare, bare_str != name, sigil, &map))
            .or_else(|| Symbol::lookup(name).filter(|key| map.contains_key(*key)));
        key.is_some_and(|key| map.is_inited(key))
    }

    pub(super) fn nqp_attr_value(obj: &Value, name: &str) -> Option<Value> {
        // A RakuAST node's attribute is its model field (#17327).
        if let Some(field) =
            crate::runtime::types::unwrap_varref_value(obj.clone()).rakuast_get_attribute(name)
        {
            return Some(field);
        }
        // A Block's phaser table (`Block`'s `$!phasers`).
        if name == "$!phasers"
            && let Some(table) = Self::block_phaser_table(obj)
        {
            return Some(table);
        }
        if Self::nqp_attr_bare(name) == "descriptor"
            && let Some(desc) = Self::nqp_container_descriptor(obj)
        {
            return Some(desc);
        }
        let bare = Self::nqp_attr_bare(name);
        // `nqp::getattr(%h, Map, '$!storage')` / `nqp::getattr(@a, List,
        // '$!reified')` reach for the raw VMHash / VMArray a Map or List
        // wraps, so that nqp's bindkey/bindpos can build it in place. In mutsu
        // the high-level collection and its storage are one node, so the
        // answer is the raw view of that node (ADR-12666 §3.6): `islist` /
        // `ishash` 1, the same object on every read, and every write through
        // it seen by the collection.
        if matches!(bare, "reified" | "storage")
            && matches!(obj.view(), ValueView::Array(..) | ValueView::Hash(_))
        {
            return obj.raw_storage_view();
        }
        if let Some(storage) = Self::capture_storage_read(obj, bare) {
            return storage;
        }
        // `$*CU`'s `$!check-phasers`: the raw list whose closures run in the
        // unit's CHECK phase (Qwiratry's `BodyRewrite.install` pushes onto it).
        if bare == "check-phasers"
            && let ValueView::RakuAst(node) = obj.view()
            && node.class == crate::rakuast::RakuAstClass::CompUnit
        {
            return crate::unit_source_text::check_phasers_list();
        }
        if bare == "resolver"
            && let ValueView::RakuAst(node) = obj.view()
            && node.class == crate::rakuast::RakuAstClass::CompUnit
        {
            return Some(crate::runtime::attach_target::compile_resolver_handle());
        }
        // Any other attribute of a hash answers with the hash itself.
        if let ValueView::Hash(_) = obj.view() {
            return Some(obj.clone());
        }
        match obj.view() {
            ValueView::Pair(key, value) => {
                return match bare {
                    "key" => Some(Value::str(key.clone())),
                    "value" => Some(value.hash_entry_read()),
                    _ => None,
                };
            }
            ValueView::ValuePair(key, value) => {
                return match bare {
                    "key" => Some(key.clone()),
                    "value" => Some(value.hash_entry_read()),
                    _ => None,
                };
            }
            // A Capture's `@!list` is its positionals and `%!hash` its
            // nameds. Upstream NativeCall reads `@!list` off the `|c` of its
            // replacement body and hands it to `nqp::nativecall`. Rakudo keeps
            // both as a raw VMArray / VMHash (ADR-12666 §3.6). The answer
            // is a fresh one, as rakudo's is one the caller may rebind
            // elements of without touching the Capture.
            ValueView::Capture { positional, named } => {
                return match bare {
                    "list" => Some(Value::vm_array(positional.to_vec())),
                    "hash" => Some(Value::vm_hash((*named).clone())),
                    _ => None,
                };
            }
            // A Junction's `$!type` ("any"/"all"/"one"/"none") and
            // `$!eigenstates`: MUGS::Util::StructureValidator reads both to
            // validate against a junction schema. The eigenstates answer is a
            // fresh list, as rakudo's is a buffer the caller only iterates.
            // `(A | B) but Optional` is still a Junction underneath.
            ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Junction { .. }) => {
                return Self::nqp_attr_value(inner, name);
            }
            ValueView::Junction { kind, values } => {
                return match bare {
                    "type" => Some(Value::str_from(match kind {
                        JunctionKind::Any => "any",
                        JunctionKind::All => "all",
                        JunctionKind::One => "one",
                        JunctionKind::None => "none",
                    })),
                    "eigenstates" => Some(Value::array(values.to_vec())),
                    _ => None,
                };
            }
            // A value with roles mixed in keeps their attributes in its role
            // cell (`nqp::getattr($r, $r.WHAT, '$!entry-point')` on a routine
            // that does NativeCall's `Native`), the rest on the inner value.
            ValueView::Mixin(inner, mixins) => {
                return mixins
                    .role_attribute_by_name(bare)
                    .or_else(|| Self::nqp_attr_value(inner, name));
            }
            _ => {}
        }
        // A `Match`'s NQP-level attribute names are not the keys mutsu stores,
        // and a still-lazy Match is not an `Instance` at all, so neither the
        // bare-name nor the twigil spelling would find them. rakudo's `$!pos`
        // is the position the match (or cursor) reached, which `.pos` reads:
        // mutsu's `to` unless a `)>` marker narrowed `to` short of it. This is what
        // lets the cursor protocol's `nqp::getattr_i($cursor, Match, '$!pos')`
        // read where a hand-driven regex got to (#7883).
        if obj.is_match_instance() {
            return match bare {
                "pos" => obj.match_pos().map(Value::int),
                "to" => obj.match_to().map(Value::int),
                "from" => obj.match_from().map(Value::int),
                "orig" => obj.match_orig(),
                "made" | "ast" => Some(obj.match_ast().unwrap_or(Value::NIL)),
                _ => None,
            };
        }
        // A Proxy subclass instance keeps its attributes in its own cell
        // (AttrX::Mooish's `nqp::getattr($proxy, AttrProxy, '$!is-set')`).
        match obj.view() {
            // `IO::Path`'s `$!os-path` is the absolute path rakudo caches for
            // its stat-based methods; mutsu stores the path and cwd instead.
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if bare == "os-path" && class_name.resolve() == "IO::Path" => {
                Self::io_path_os_path(&attributes)
            }
            ValueView::Instance { attributes, .. } => {
                Self::nqp_attr_in_cell(&attributes, bare, name)
            }
            ValueView::Proxy {
                subclass: Some((_, attributes)),
                ..
            } => Self::nqp_attr_in_cell(attributes, bare, name),
            _ => None,
        }
    }

    /// `IO::Path`'s `$!os-path`: its `path` made absolute against its `cwd`
    /// (the process cwd when it has none), lexically.
    // Cost: O(p), p = path length.
    fn io_path_os_path(attributes: &crate::value::InstanceAttrs) -> Option<Value> {
        let attrs = attributes.as_map();
        let path = attrs.get("path")?.to_string_value();
        if path.starts_with('/') {
            return Some(Value::str(path));
        }
        let cwd = match attrs.get("cwd") {
            Some(c) => std::path::PathBuf::from(c.to_string_value()),
            None => std::env::current_dir().ok()?,
        };
        Some(Value::str(cwd.join(path).to_string_lossy().into_owned()))
    }

    /// The attribute `bare`/`name` of an instance's attribute cell.
    // Cost: O(1), a few attribute-map probes.
    fn nqp_attr_in_cell(
        attributes: &crate::value::InstanceAttrs,
        bare: &str,
        name: &str,
    ) -> Option<Value> {
        // Read under the guard: cloning the whole map to read one key made
        // every getattr O(attributes) (#9134).
        let attrs = attributes.as_map();
        if bare == "storage"
            && let Some(storage) = attrs.get(crate::symbol::wk::hash_storage())
        {
            return Some(storage.raw_storage_view().unwrap_or_else(|| storage.clone()));
        }
        if bare == "reified"
            && let Some(storage) = attrs.get(crate::symbol::wk::array_storage())
        {
            return Some(storage.raw_storage_view().unwrap_or_else(|| storage.clone()));
        }
        attrs
            .get_vivify(bare)
            .or_else(|| {
                if bare == name {
                    None
                } else {
                    attrs.get_vivify(name)
                }
            })
            .cloned()
    }
}
