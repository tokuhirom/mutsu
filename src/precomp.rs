//! Module precompilation cache.
//!
//! Caches the parsed AST (`Vec<Stmt>`) for loaded modules on disk so that
//! subsequent runs can skip the parse step when the source has not changed.
//!
//! ## Parsing is not a pure function
//!
//! Skipping the parse is only sound if parsing is `source -> AST`. It is not:
//! the parser also writes thread-local state that the rest of the runtime reads
//! afterwards. A cache hit performs none of those writes, so anything that
//! depends on them behaved differently depending on whether the cache happened
//! to be warm — the same program, two different results.
//!
//! Three such effects are proven and are therefore captured in the cache entry
//! (`ParseEffects`) and replayed on a hit:
//!
//! - **the language revision** the module's `use vX` selected. Without the
//!   replay, code running while the module's mainline executes saw the
//!   *importer's* revision (this made `roast/S14-roles/versioning.t` pass on a
//!   cold cache and fail on every run after it).
//! - **parse warnings**, which were emitted on the first run and then silently
//!   vanished on every subsequent one.
//! - **parser type facts**, including user types, enum types, and enum values.
//!   The compiler consults these facts when classifying lowercase native aliases
//!   and hyphenated qualified enum members, so omitting them made a warm cache
//!   take a different compile path from a cold cache.
//! - **declarator documentation** (`#|` / `#=`), which the parser attaches to
//!   declarations (ADR-0136) and the module's `$=pod` / `.WHY` are built from.
//!
//! Anything new the parser starts recording in a thread-local must be added to
//! `ParseEffects` too, or it becomes the next cache-state-dependent bug. A
//! deliberate non-entry: inline `module Foo { ... is export }` registrations
//! (`INLINE_MODULE_EXPORTS`) were measured to behave identically cold and warm,
//! because the importer's own parse-time export scan registers them. That scan
//! now has a disk cache of its own ([`crate::scan_cache`]), so it carries the
//! registrations in its entry and replays them on a hit — the guarantee holds,
//! but it is no longer free.
//!
//! ## Cache layout
//!
//! Cache files are stored under `$HOME/.cache/mutsu/precomp/` (or a
//! platform-appropriate cache directory). Each cached module is stored as
//! `{cache_dir}/{hex_hash}.bin` where `hex_hash` is a hash of the canonical
//! source path.
//!
//! ## Cache key
//!
//! A cache entry is valid when ALL of the following match:
//! - The stored canonical source path matches the one being loaded. The file
//!   name is only a 64-bit hash of that path, so without this an (astronomically
//!   unlikely) hash collision would serve another module's AST; the entry has to
//!   be able to name itself.
//! - The source file modification time matches the stored mtime
//! - The source content hash matches the stored hash
//! - The interpreter version matches the stored version stamp. The stamp embeds
//!   the running executable's mtime, so a rebuilt mutsu (with different parse /
//!   prelude-injection / AST-lowering logic) never reuses an older build's cache
//!   — the stored AST is post-transform, and those transforms live in the binary.
//!
//! ## Serialization
//!
//! Uses `bincode` to serialize `Vec<Stmt>` (the parsed AST). All AST types
//! (`Stmt`, `Expr`, `ParamDef`, etc.) derive `serde::Serialize` and
//! `serde::Deserialize`. The `Value` enum uses custom serde that supports
//! only the subset of variants that can appear in AST literals.

pub(crate) mod begin_log;
pub(crate) mod bytecode;
pub(crate) mod plan_file;
pub(crate) mod private_files;

use crate::ast::Stmt;
use std::collections::hash_map::DefaultHasher;
use std::fs;
use std::hash::{Hash, Hasher};
use std::io;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

#[cfg(test)]
thread_local! {
    static TEST_CACHE_DIR: std::cell::RefCell<Option<PathBuf>> = const {
        std::cell::RefCell::new(None)
    };
}

/// Magic bytes for the cache format. Bump the trailing byte whenever the
/// on-disk encoding changes so stale caches are cleanly rejected by the magic
/// check rather than mis-decoded. `MTS2` marks the bincode 2 (varint) encoding.
const CACHE_MAGIC: &[u8; 4] = b"MTS2";

/// The interpreter version stamp embedded in cache files.
/// Cache is invalidated whenever this changes.
/// Includes the crate version, a cache format version that should be bumped
/// whenever the AST enum layout changes (adding/removing/reordering variants),
/// and the running executable's modification time.
///
/// The executable mtime is essential: the cache stores the AST *after* compile-
/// time transforms (the NativeCall `Pointer` / `Rational` prelude injection,
/// roast-directive preprocessing). Those transforms live in
/// the binary, not the source, so a rebuilt mutsu that changes any of them must
/// not reuse a cache produced by an older build. The crate version is a fixed
/// "0.1.0" across every dev build and CACHE_FORMAT_VERSION only tracks enum
/// layout, so neither catches logic changes — which is why a stale post-injection
/// AST could survive the prelude-injection fix and resurface as an undeclared
/// `Pointer`. Stamping the exe mtime invalidates the cache on every rebuild,
/// removing the need to manually `rm` the cache after parser/compiler changes.
pub(crate) fn interpreter_version() -> String {
    // Bump CACHE_FORMAT_VERSION when Stmt/Expr/Value enum variants change,
    // or when `CacheMetadata` / `ParseEffects` gain or lose a field.
    // 9: `Value` gained `BufStorage` (ADR-0015 P2), which also shifted the
    // serialized `SerValue` discriminants after `Array`.
    // 10: `BufStorage`'s element descriptor became `ElemKind` (ADR-0015 P3),
    // so its third field serializes as an enum rather than a bool.
    // 11: `Expr::DoBlock` gained `origin: DoBlockOrigin` (GH-7635), so a
    // cached node from an older build deserializes a field short.
    // 12: `SerValue::Instance` gained `sig_info`, so a cached `Signature`
    // literal now carries its structured parameter data instead of an id
    // pointing at a side table the cache cannot reach.
    // 14: `Expr::AnonSub` gained `doc` and `ParseEffects` gained `decl_docs`
    // (declarator docs attached by the parser, ADR-0136).
    // 15: `Expr::Subst`/`NonDestructiveSubst` and `SerValue::RegexWithAdverbs`
    // lost `perl5` (the `:P5` regex adverb is gone, ADR-0138).
    // 16: `SerValue` gained `RegexDeclared` (a grammar token's verbatim
    // declaration text), shifting the discriminants after `Regex`.
    // 21: source spelling records gained semicolon-separated array sections.
    // 22: source spelling records gained labelled blocks and imported terms.
    // 26: `ModuleLoadFacts` gained `routine_enums` (#13010).
    // 27: `CompiledFunction` and `TrChunk` carry hidden-from-backtrace metadata.
    // 28: `Stmt::MarkBoundContainer` is gone (ADR-0097), shifting the `Stmt`
    // discriminants after it.
    // 29: `BindingDesc` lost `deleted_index_sym` (ADR-0097).
    // 30: `BindingDesc` lost `bound_slice_sym` (ADR-0097).
    // 31: `CompiledCode` lost `names_var_method` (ADR-0097).
    // 32: named method calls carry their resolved receiver slot; BindingDesc
    // lost scalar_no_container_sym, replaced by the binding's readonly kind.
    // 33: variable and call-assignment declarations carry anonymous provenance.
    // 34: our scalar declarations carry their own optional constraint.
    // 35: split package runtime bodies carry their own our aliases.
    // 36: package declarations and bytecode retain executable traits.
    // 37: class/role plans distinguish compiler-qualified declaration names.
    // 38: ancestor publication; 39: compiled attribute traits and bracket spelling.
    // 40: Method initializers retain their declaration/prototype identity.
    // 41: Role headers retain the written interleaving of trait families.
    // 42: `ModuleLoadFacts` gained `my_constant_names` (#14330).
    // 43: composition Whatever spelling retains the unexpanded source operand.
    // 44: static regex named captures distinguish hash aliases.
    // 45: interpolating word quotes retain their source delimiter.
    // 46: compile inputs record the scan behind a `use`'s block bindings.
    // 54: `Stmt::SetLine` carries the statement's source range (ADR-10723 §4).
    // 55: `OpCode::IndexAssignLocal` split from `IndexAssignExprNamed`, which
    // lost `target_slot` (ADR-14632 §2.5).
    // 61: `ParamTarget::Literal` (ADR-15761).
    // 62: `CompiledFunction` gained `inner_subs_are_closures` (#17497).
    // 63: `OpCode::CallOnCodeVar` gained `local_slot`.
    // 64: `CompiledDeclExpr` gained `reads_attributes`.
    // 65: `CompiledCode` lost `type_body_written_lexicals` (ADR-16595 slice 5).
    // 66: `OpCode::StashVarDeclInit` gained `keep_raw` and `OpCode::ApplyVarTrait`
    // gained `raw_init` (ADR-10779 D3).
    // 67: `OpCode::MarkSigillessBindSource` lost its name operand and
    // `OpCode::MarkSigillessBind` gained `from_stack` (ADR-10779 D3).
    // 69: `Stmt::TempMethodAssign`'s value became optional and it gained
    // `is_let` (#18392).
    // 70: `CompiledSubDeclPlan` gained `block_operator_set` (#17771).
    // 71: `Expr::Subst` / `NonDestructiveSubst` `nth`/`x` became expressions
    // (#18816); `Expr::MatchRegexDynamicAdverbs` gained `nth_expr`/`x_expr`,
    // and `SerValue::RegexWithAdverbs` lost `repeat`/`nth` (#18833).
    // 72: `CompiledCode` gained `declared_in_block` (#18083).
    // 73: TRIR's `TrInnerCall` / `TrMethodCall` gained `line` (#18080).
    // 74: compile inputs record the static-outer latch (#19166); an older
    // entry compiled unlatched lacks the question and must not be served.
    // 75: TRIR gained the fused constant-add ops `AddLocalIC`/`AddRefIC` and
    // their in-place forms (#8673).
    // 76: TRIR gained `JumpAtPosIOuter`, `JumpCmpOrdAtRefC`/`SlotC`,
    // `CopyObjLocal` and `UnboxILocal` (#8673).
    // 77: `CompiledCode` gained `readonly_loop_params` (#19406).
    // 78: TRIR gained `ShiftCopyRun`/`ScanAtPosIRef`, the typed class and
    // string ops (`FindCClassS`, `IsCClassS`, `IndexS`, `StrToCodesS`,
    // `StrFromCodesS`, `P6ScalarWithValueS`), and `TrChunk::copy_masks`
    // (#8673).
    // 79: `OpCode::NqpIsTypeC` (an `nqp::istype` site with a constant type
    // operand, #8673) shifts the `OpCode` discriminants after `NqpCreateC`.
    // 80: write-through calls use Expr::LvalueCall (ADR-17198).
    // 81: ItemizeVar carries the compiler-resolved source slot (#8087).
    // 82: `SubScope::WrittenMy` and `OpCode::ApplyVarTrait { scope }` (#20471).
    // 83: `TrChunk` gained `lexical_routines` (ADR-20992, frame-lexical
    // calls out of a TRIR body).
    // 84: `TrOuter` gained `written` and `TrOp` gained `StoreOuter`
    // (ADR-20992 B.3's write half).
    // 85: `TrOp` gained `ForInit` and `ForNext` (ADR-20992 B.2).
    // 86: `TrOp` gained `CallDefined` (ADR-20992 B.1), which shifts the
    // discriminants after `TruthyDefined`.
    // 87: `TrOp` gained `MakeClosure` and `TrChunk` gained `closures`
    // (ADR-20992 B.6).
    // 88: `Stmt` gained `LanguageVersion` (#21127), which shifts
    // the discriminants after it.
    // 89: `Stmt` gained `WillGroup` (ADR-21128 slice 2), which shifts the
    // discriminants after `SyntheticBlock`.
    // 90: `SigParam` gained `target` (#21126).
    // 91: `OpCode::KeyUpvalueAt` (#21212) shifts the `OpCode` discriminants
    // after `KeyUpvalue`.
    // 92: `CompiledClassDeclPlan` gained `is_grammar` (#21410).
    // 93: `Stmt` gained `BindGroup` and `ReadonlyBindGroup` (ADR-21128
    // slice 3), which shift the discriminants after `WillGroup`.
    // 94: `Stmt` gained `DestructureGroup` (ADR-21128 slice 4).
    // 95: `Stmt` gained `GroupDecl` (ADR-21128 slice 5).
    // 96: `BindingDesc` gained `local_constraint` (#14702).
    // 97: `Stmt` gained `TermDeclGroup` (ADR-21128 slice 6).
    // 98: `CompiledFunction` gained `keeps_returned_proxy` (#21684).
    // 99: `CompiledCode` gained `block_lexical_routines` (ADR-20766).
    // 100: `Stmt` gained `MethodAssignGroup` (ADR-21128 slice 7).
    // 101: `CompiledClassDeclPlan` gained `in_nested_scope` (#22010).
    // 102: `Stmt` gained `LoopCondDeclGroup` (ADR-21128 slice 8).
    // 103: `CompiledSubDeclPlan` gained `mainline_block` (ADR-20766).
    // 104: `Stmt` gained `AttributeDeclGroup` (ADR-21128 slice 9).
    // 105: `Stmt` gained `DeclCompoundGroup` (ADR-21128 §6.10).
    // 106: `Stmt` gained `PackageHeaderGroup` (ADR-21128 slice 10).
    // 107: `TrInlineRegion` gained `line` (#22111).
    // 108: `CompiledAttrDecl` gained `handle_exprs` (#21992).
    // 109: `DocComment` (in `ParseEffects::decl_docs`) gained `line`.
    // 110: `CompiledCode` gained `return_spec_capture_free` (ADR-21102).
    // 111: `LexicalStashRoutines` gained `Keyed` (#9171).
    // 112: `CompiledCode` gained `param_types_capture_free`.
    // 113: `TrReturnCheck` gained `cached_package` (ADR-21102 §2.5).
    // 114: `OpCode::SetUpvalue` (#18274).
    // 115: `Expr` gained `Host` (ADR-21905 D2).
    // 116: `OpCode::MopMacro` (ADR-22082).
    // 117: `Literal` holds common kinds natively, not as a `Value` (ADR-21905 D2).
    // 120: regex literals in the AST are `RegexLit`s, not `Value`s (ADR-21905 slice 6b).
    // 121: a parse-time lowered RakuAST statement holds a `Literal` (ADR-21905 slice 7).
    const CACHE_FORMAT_VERSION: u32 = 121;
    // The exe mtime cannot change while this process runs, so stat it once —
    // every cache validation used to re-stat the (large) binary per module.
    static VERSION: std::sync::OnceLock<String> = std::sync::OnceLock::new();
    VERSION
        .get_or_init(|| {
            let exe_stamp = std::env::current_exe()
                .and_then(fs::metadata)
                .and_then(|m| m.modified())
                .ok()
                .and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok())
                .map(|d| d.as_nanos())
                .unwrap_or(0);
            format!(
                "{}+cf{}+fe{}+exe{}{}",
                env!("CARGO_PKG_VERSION"),
                CACHE_FORMAT_VERSION,
                crate::rakuast::frontend::cache_tag(),
                exe_stamp,
                crate::trir::inline_cache_tag()
            )
        })
        .clone()
}

/// Whether the cache is on unless a caller turns it off.
///
/// `MUTSU_PRECOMP=0` disables it process-wide, which `--no-precomp` could not do:
/// that flag only reaches interpreters built by `main.rs`, so a test harness, a
/// CI step, or an embedding host had no way to exercise the no-cache path.
/// Any other value (or an unset variable) leaves the cache enabled.
pub(crate) fn enabled_by_default() -> bool {
    #[cfg(not(target_arch = "wasm32"))]
    {
        // Read once per process: `Interpreter::new` asks on every construction,
        // and `std::env::var` locks the environment and allocates a `String` for
        // the answer. The variable is a process-wide switch, so a later
        // `set_var` was never meant to change an already-built interpreter's
        // default anyway (`precomp_enabled` is a per-interpreter field the CLI
        // overrides directly).
        static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
        *ENABLED.get_or_init(|| {
            std::env::var("MUTSU_PRECOMP")
                .map(|v| v != "0")
                .unwrap_or(true)
        })
    }
    #[cfg(target_arch = "wasm32")]
    {
        true
    }
}

/// Compute a deterministic hash of a canonical file path for use as cache filename.
pub(super) fn path_hash(path: &Path) -> String {
    path_hash_hex(&path.to_string_lossy())
}

/// The same path hash, for callers holding the path as a string (the module
/// scan cache, which names its entries exactly the way this one does).
pub(crate) fn path_hash_hex(path: &str) -> String {
    let mut hasher = DefaultHasher::new();
    path.hash(&mut hasher);
    format!("{:016x}", hasher.finish())
}

/// Get the cache directory, creating it if needed.
/// Returns an error if the cache directory cannot be determined or created.
pub(super) fn cache_dir() -> io::Result<PathBuf> {
    #[cfg(test)]
    if let Some(dir) = TEST_CACHE_DIR.with(|cell| cell.borrow().clone()) {
        private_files::ensure_private_dir(&dir)?;
        return Ok(dir);
    }

    let base = if let Ok(xdg) = std::env::var("XDG_CACHE_HOME") {
        PathBuf::from(xdg)
    } else if let Ok(home) = std::env::var("HOME") {
        PathBuf::from(home).join(".cache")
    } else {
        return Err(io::Error::new(
            io::ErrorKind::NotFound,
            "neither XDG_CACHE_HOME nor HOME is set",
        ));
    };
    // `<cache>/mutsu` and everything below it are mutsu's, so each is checked
    // to be the current user's private directory (#14516); the user's cache
    // root itself is not.
    let root = base.join("mutsu");
    private_files::ensure_private_dir(&root)?;
    let dir = root.join("precomp");
    private_files::ensure_private_dir(&dir)?;
    Ok(dir)
}

/// A cache directory next to the precompilation cache, for the other caches
/// keyed the same way (currently [`crate::scan_cache`]). Sharing the root
/// means one `~/.cache/mutsu` to clear and one test override to set.
pub(crate) fn sibling_cache_dir(name: &str) -> io::Result<PathBuf> {
    let precomp_dir = cache_dir()?;
    let root = precomp_dir
        .parent()
        .map(Path::to_path_buf)
        .unwrap_or(precomp_dir);
    let dir = root.join(name);
    private_files::ensure_private_dir(&dir)?;
    Ok(dir)
}

/// Set (or clear) the cache root used by tests, so a test never writes into
/// the developer's real `~/.cache/mutsu`.
#[cfg(test)]
pub(crate) fn set_test_cache_dir(dir: Option<PathBuf>) {
    TEST_CACHE_DIR.with(|cell| *cell.borrow_mut() = dir);
}

/// Cleared by `--no-precomp` (via `Interpreter::set_precomp_enabled`), which
/// otherwise only reaches the interpreter it was passed to. The parser's
/// module export scan runs with no interpreter in scope, so its cache needs a
/// process-wide switch of its own to read.
static PROCESS_ENABLED: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(true);

/// Mirror an interpreter's precompilation setting into the process-wide switch
/// the parser-side caches read.
pub(crate) fn set_process_enabled(enabled: bool) {
    PROCESS_ENABLED.store(enabled, std::sync::atomic::Ordering::Relaxed);
}

/// Whether on-disk caching is permitted at all in this process — the
/// `MUTSU_PRECOMP=0` environment switch and the `--no-precomp` flag combined.
pub(crate) fn enabled_for_process() -> bool {
    PROCESS_ENABLED.load(std::sync::atomic::Ordering::Relaxed) && enabled_by_default()
}

pub(super) fn warn_cache_unavailable(err: &dyn std::fmt::Display) {
    static WARNED: std::sync::OnceLock<()> = std::sync::OnceLock::new();
    if WARNED.set(()).is_ok() {
        eprintln!("Warning: precompilation cache is unavailable: {err}");
    }
}

/// The thread-local parser state a module's parse leaves behind, which a cache
/// hit would otherwise skip. See the module docs for why this exists and what
/// belongs in it.
#[derive(Debug, Default, Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) struct ParseEffects {
    /// The language revision the parser was left in — the module's own `use vX`,
    /// or the 6.d default. Replayed so the module's mainline runs under its own
    /// revision, exactly as it does on a cache miss.
    pub(crate) language_version: String,
    /// Warnings the parse emitted, so a warm run reports them like a cold one.
    pub(crate) warnings: Vec<String>,
    /// User type names registered by the parse. Cached AST compilation still
    /// consults this parser-side index for lowercase native aliases in return
    /// constraints and for ambiguous qualified enum members.
    #[serde(default)]
    pub(crate) type_names: Vec<String>,
    /// The enum subset of `type_names`, used by qualified enum-member parsing.
    #[serde(default)]
    pub(crate) enum_type_names: Vec<String>,
    /// User enum values used by definite-return classification.
    #[serde(default)]
    pub(crate) enum_value_names: Vec<String>,
    /// The declarator documentation the parse attached (ADR-0136), which the
    /// module's `$=pod` and `.WHY` are built from.
    #[serde(default)]
    pub(crate) decl_docs: Vec<crate::decl_doc::DocComment>,
    /// The content-addressed parse session the AST was minted under
    /// (`ModuleUnit::parse_session`), or `None` for a parse under the process
    /// counters. Its declaration ids and anonymous names are then the ones a
    /// fresh parse of that unit produces, so only such an entry may feed a
    /// compile the bytecode cache stores (ADR-11756 §2.3).
    #[serde(default)]
    pub(crate) parse_session: Option<u64>,
}

/// A cached compilation unit: the AST plus the parse effects to replay.
pub(crate) struct CachedUnit {
    pub(crate) stmts: Vec<Stmt>,
    pub(crate) effects: ParseEffects,
}

/// Metadata stored alongside the cached AST.
#[derive(serde::Serialize, serde::Deserialize)]
struct CacheMetadata {
    /// Canonical path of the source this entry was built from. The cache file
    /// name is only a hash of it, so storing it lets the entry be verified
    /// rather than merely assumed to belong to the file being loaded.
    source_path: String,
    /// Source file modification time as nanoseconds since UNIX epoch.
    mtime_nanos: u128,
    /// Hash of source content at cache write time.
    source_hash: Option<u64>,
    /// Interpreter version at the time of caching.
    version: String,
    /// Parser side effects to replay on a hit.
    effects: ParseEffects,
}

/// Upper bound on any single allocation a cache decode may request.
///
/// Decoding is fallible but *allocation* is not: `bincode` reads a length prefix
/// and asks for that much memory before it can report a mismatch, so a corrupt
/// entry made the allocator abort the whole process (SIGABRT) where `.ok()?`
/// looks like it would yield a clean cache miss. A limit turns that into a
/// `DecodeError`, i.e. a cache miss and a reparse.
///
/// 256 MiB is far above any real entry (the largest module ASTs are a few MiB)
/// and far below "the machine's memory", which is the only bound the encoding
/// itself imposes.
const MAX_DECODE_ALLOC: usize = 256 * 1024 * 1024;

pub(crate) fn decode_config() -> impl bincode::config::Config {
    // A host value in the bytes decodes through the host's codec; the
    // decoders reach for this config, so the codec is in place before they
    // run.
    crate::value::install_host_value_codec();
    bincode::config::standard().with_limit::<MAX_DECODE_ALLOC>()
}

/// Try to load a cached compilation unit for the given source file.
///
/// `source` is the file's content when the caller has already read it —
/// content-hash validation then hashes the in-memory bytes instead of
/// re-reading the file. Pass `None` to read from disk.
///
/// Returns `Some(unit)` if a valid cache entry exists, `None` otherwise.
pub(crate) fn load_cached_unit(source_path: &Path, source: Option<&str>) -> Option<CachedUnit> {
    let canonical = source_path.canonicalize().ok()?;
    let dir = cache_dir().ok()?;
    let hash = path_hash(&canonical);
    let cache_file = dir.join(format!("{}.bin", hash));

    if !cache_file.exists() {
        return None;
    }

    let data = private_files::read_private(&cache_file).ok()?;
    if data.len() < 4 {
        return None;
    }

    // Check magic bytes
    if &data[0..4] != CACHE_MAGIC {
        return None;
    }

    // Deserialize: metadata length (u32) + metadata + ast
    let rest = &data[4..];
    if rest.len() < 4 {
        return None;
    }
    let meta_len = u32::from_le_bytes([rest[0], rest[1], rest[2], rest[3]]) as usize;
    let rest = &rest[4..];
    if rest.len() < meta_len {
        return None;
    }

    let (meta, _): (CacheMetadata, usize) =
        bincode::serde::decode_from_slice(&rest[..meta_len], decode_config()).ok()?;
    let ast_data = &rest[meta_len..];

    // Validate that the entry actually describes this file. The cache file name
    // is a 64-bit hash of the path, so a collision would otherwise hand back
    // another module's AST.
    if meta.source_path != canonical.to_string_lossy() {
        return None;
    }

    // Validate version
    if meta.version != interpreter_version() {
        // Version mismatch — remove stale cache
        let _ = fs::remove_file(&cache_file);
        return None;
    }

    // Validate mtime
    let source_mtime = source_mtime_nanos(source_path)?;
    if meta.mtime_nanos != source_mtime {
        // Source changed — remove stale cache
        let _ = fs::remove_file(&cache_file);
        return None;
    }
    // Validate source content hash. Missing hash indicates an old cache format;
    // drop it to avoid stale cache hits on coarse mtime filesystems.
    let Some(expected_hash) = meta.source_hash else {
        let _ = fs::remove_file(&cache_file);
        return None;
    };
    let current_hash = match source {
        Some(code) => content_hash(code.as_bytes()),
        None => source_content_hash(source_path)?,
    };
    if expected_hash != current_hash {
        let _ = fs::remove_file(&cache_file);
        return None;
    }

    bincode::serde::decode_from_slice(ast_data, decode_config())
        .ok()
        .map(|(stmts, _)| CachedUnit {
            stmts,
            effects: meta.effects,
        })
}

/// Encode a unit's statements the way the AST entry stores them.
// Cost: O(n), n = size of the AST.
pub(crate) fn encode_stmts(stmts: &[Stmt]) -> Option<Vec<u8>> {
    bincode::serde::encode_to_vec(stmts, bincode::config::standard()).ok()
}

/// Decode statements written by [`encode_stmts`].
// Cost: O(n), n = size of the encoding.
pub(crate) fn decode_stmts(bytes: &[u8]) -> Option<Vec<Stmt>> {
    bincode::serde::decode_from_slice(bytes, decode_config())
        .ok()
        .map(|(stmts, _)| stmts)
}

/// A unit's retained source-syntax parser tree and its declarator docs (what
/// `$*CU` is built from), as a module's precompilation entry stores it.
pub(crate) type RetainedUnit = (Vec<Stmt>, Vec<crate::decl_doc::DocComment>);

/// Encode a retained unit for [`decode_retained_unit`].
// Cost: O(n), n = size of the tree.
pub(crate) fn encode_retained_unit(unit: &RetainedUnit) -> Option<Vec<u8>> {
    bincode::serde::encode_to_vec(unit, bincode::config::standard()).ok()
}

/// Decode a retained unit written by [`encode_retained_unit`].
// Cost: O(n), n = size of the encoding.
pub(crate) fn decode_retained_unit(bytes: &[u8]) -> Option<RetainedUnit> {
    bincode::serde::decode_from_slice(bytes, decode_config())
        .ok()
        .map(|(unit, _)| unit)
}

/// Save a parsed compilation unit — the AST *and* the parse effects to replay —
/// to the cache for the given source file.
///
/// Errors are silently ignored (cache is best-effort).
pub(crate) fn save_cached_unit(source_path: &Path, stmts: &[Stmt], effects: &ParseEffects) {
    let Some(canonical) = source_path.canonicalize().ok() else {
        return;
    };
    let dir = match cache_dir() {
        Ok(dir) => dir,
        Err(err) => {
            warn_cache_unavailable(&err);
            return;
        }
    };
    let Some(source_mtime) = source_mtime_nanos(source_path) else {
        return;
    };
    static PRUNED: std::sync::OnceLock<()> = std::sync::OnceLock::new();
    prune_cache_once(&dir, &PRUNED);

    let hash = path_hash(&canonical);
    let cache_file = dir.join(format!("{}.bin", hash));

    let meta = CacheMetadata {
        source_path: canonical.to_string_lossy().into_owned(),
        mtime_nanos: source_mtime,
        source_hash: source_content_hash(source_path),
        version: interpreter_version(),
        effects: effects.clone(),
    };

    let Ok(meta_bytes) = bincode::serde::encode_to_vec(&meta, bincode::config::standard()) else {
        return;
    };
    let Ok(ast_bytes) = bincode::serde::encode_to_vec(stmts, bincode::config::standard()) else {
        return;
    };

    let meta_len = meta_bytes.len() as u32;
    let mut data = Vec::with_capacity(4 + 4 + meta_bytes.len() + ast_bytes.len());
    data.extend_from_slice(CACHE_MAGIC);
    data.extend_from_slice(&meta_len.to_le_bytes());
    data.extend_from_slice(&meta_bytes);
    data.extend_from_slice(&ast_bytes);

    // Write atomically and privately via a scratch file + rename.
    if let Err(err) = private_files::write_private(&cache_file, &data) {
        warn_cache_unavailable(&err);
    }
}

/// Upper bound on cache entry files (`.bin`, plus `.code` in the precomp
/// directory) before the oldest are evicted.
const MAX_CACHE_ENTRIES: usize = 4096;

/// Evict the oldest entries when the cache grows past `MAX_CACHE_ENTRIES`.
///
/// Nothing ever removed an entry whose source path stopped being loaded, so the
/// directory grew without bound — one real checkout had accumulated 12,355 files
/// across renamed/deleted modules and abandoned worktrees. Entries are cheap to
/// rebuild (that is the whole point of a cache), so evicting by file mtime —
/// which a regenerated entry refreshes, making this an approximate LRU — is
/// enough.
///
/// The same sweep also removes abandoned scratch files. `save_cached_unit`
/// cleans up its own on any failure it can observe, but a process killed between
/// the write and the rename leaves one behind, and since the name is now
/// per-writer (see `private_files::scratch_path`) it will never be reused. They are only
/// dropped once they are old enough that no live writer could still own them.
///
/// Runs at most once per process, and only from the save path, so a warm run
/// that never writes never pays for the scan. The `once` guard is the caller's,
/// so each cache directory (this one and the module scan cache's) gets its own.
pub(crate) fn prune_cache_once(dir: &Path, once: &std::sync::OnceLock<()>) {
    if once.set(()).is_err() {
        return;
    }
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    const STALE_TEMP_AGE: std::time::Duration = std::time::Duration::from_secs(60 * 60);
    let mut files: Vec<(SystemTime, PathBuf)> = entries
        .flatten()
        .filter(|e| {
            let path = e.path();
            if path.extension().is_some_and(|ext| ext == "tmp") {
                let abandoned = e
                    .metadata()
                    .and_then(|m| m.modified())
                    .ok()
                    .and_then(|t| t.elapsed().ok())
                    .is_some_and(|age| age > STALE_TEMP_AGE);
                if abandoned {
                    let _ = fs::remove_file(&path);
                }
                return false;
            }
            // An AST entry (`.bin`) and its compiled section (`.code`,
            // `precomp::bytecode`) are pruned alike; each is validated on its
            // own, so evicting one of a pair leaves the other usable.
            path.extension()
                .is_some_and(|ext| ext == "bin" || ext == "code")
        })
        .filter_map(|e| {
            let modified = e.metadata().ok()?.modified().ok()?;
            Some((modified, e.path()))
        })
        .collect();
    if files.len() <= MAX_CACHE_ENTRIES {
        return;
    }
    // Oldest first, then drop everything past half the cap so the next prune is
    // not immediately due again.
    files.sort_by_key(|(modified, _)| *modified);
    let keep = MAX_CACHE_ENTRIES / 2;
    for (_, path) in files.iter().take(files.len() - keep) {
        let _ = fs::remove_file(path);
    }
}

/// Get the modification time of a file as seconds since UNIX epoch.
pub(crate) fn source_mtime_nanos(path: &Path) -> Option<u128> {
    let metadata = fs::metadata(path).ok()?;
    let modified = metadata.modified().ok()?;
    let duration = modified.duration_since(SystemTime::UNIX_EPOCH).ok()?;
    Some(duration.as_nanos())
}

pub(crate) fn source_content_hash(path: &Path) -> Option<u64> {
    let bytes = fs::read(path).ok()?;
    Some(content_hash(&bytes))
}

/// Hash source bytes the same way `source_content_hash` does, so an in-memory
/// hash validates against an entry written from a disk read (and vice versa).
///
/// A fixed-seed foldhash: the value is stored in cache entries, so it must not
/// vary between processes, and it is computed several times per `use` of a
/// module (SipHash cost ~38k instructions per call on `Test.rakumod`, #11756).
/// It only has to notice a changed source, next to the path and mtime checks;
/// it is not a security boundary.
// Cost: O(n), n = bytes.
pub(crate) fn content_hash(bytes: &[u8]) -> u64 {
    use std::hash::BuildHasher;
    foldhash::quality::FixedState::with_seed(0x6d75_7473_755f_7372).hash_one(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{Expr, Stmt};

    use std::io::Write;

    #[test]
    fn roundtrip_simple_ast() {
        let stmts = vec![
            Stmt::Say(vec![Expr::Literal(crate::ast::Literal::int(42))]),
            Stmt::Expr(Expr::Literal(crate::ast::Literal::str("hello".to_string()))),
        ];

        // Create a temporary source file
        let dir = tempdir("roundtrip");
        let source = dir.join("test.rakumod");
        {
            let mut f = fs::File::create(&source).unwrap();
            writeln!(f, "say 42;").unwrap();
        }

        // Save and load
        save_cached_unit(&source, &stmts, &ParseEffects::default());
        let loaded = load_cached_unit(&source, None);
        assert!(loaded.is_some(), "cache should return Some");
        let loaded = loaded.unwrap().stmts;
        assert_eq!(loaded.len(), 2);

        // Verify round-trip preserves structure
        assert!(matches!(&loaded[0], Stmt::Say(args) if args.len() == 1));
        assert!(matches!(
            &loaded[1],
            Stmt::Expr(Expr::Literal(lit)) if matches!(lit.view(), crate::ast::LitView::Str(_))
        ));

        // Clean up
        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn in_memory_source_validates_like_disk_read() {
        // Callers that already read the source pass it in; the content-hash
        // check must accept the same bytes and reject different ones without
        // consulting the file.
        let stmts = vec![Stmt::Say(vec![Expr::Literal(crate::ast::Literal::int(1))])];

        let dir = tempdir("memhash");
        let source = dir.join("test-mem.rakumod");
        let code = "say 1;\n";
        fs::write(&source, code).unwrap();

        save_cached_unit(&source, &stmts, &ParseEffects::default());
        assert!(
            load_cached_unit(&source, Some(code)).is_some(),
            "in-memory bytes matching the file must validate"
        );
        assert!(
            load_cached_unit(&source, Some("say 2;\n")).is_none(),
            "in-memory bytes differing from cache-time content must miss"
        );

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn cache_invalidated_on_mtime_change() {
        let stmts = vec![Stmt::Say(vec![Expr::Literal(crate::ast::Literal::int(1))])];

        let dir = tempdir("mtime");
        let source = dir.join("test2.rakumod");
        {
            let mut f = fs::File::create(&source).unwrap();
            writeln!(f, "say 1;").unwrap();
        }

        save_cached_unit(&source, &stmts, &ParseEffects::default());
        assert!(load_cached_unit(&source, None).is_some());

        // Touch the file (update mtime)
        std::thread::sleep(std::time::Duration::from_secs(2));
        {
            let mut f = fs::File::create(&source).unwrap();
            writeln!(f, "say 2;").unwrap();
        }

        // Cache should now be invalid
        assert!(load_cached_unit(&source, None).is_none());

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn version_stamp_includes_exe_mtime() {
        // The version stamp must embed the running executable's mtime so a
        // rebuilt binary invalidates caches that hold post-transform ASTs.
        // The test runner is a real on-disk binary, so the stamp must resolve
        // to a non-zero value (a "+exe0" fallback would silently disable the
        // protection).
        let v = interpreter_version();
        assert!(
            v.contains("+exe"),
            "version stamp must carry exe component: {v}"
        );
        assert!(
            !v.ends_with("+exe0"),
            "exe mtime should resolve to a real timestamp, got: {v}"
        );
    }

    #[test]
    fn cached_lexical_class_gets_a_fresh_decl_id() {
        // A `my class` decl_id is not serialized (it is only unique within the
        // process that minted it). A cache hit must still give the node a
        // non-zero id, as a re-parse would: a 0 opted the class out of its
        // lexical storage name, so a module's `my class` was registered under
        // a different key cold (parsed) than warm (cached) (#9733).
        let decl_ids = |stmts: &[Stmt]| -> Vec<u64> {
            stmts
                .iter()
                .filter_map(|s| match s {
                    Stmt::ClassDecl { decl_id, .. } => Some(*decl_id),
                    _ => None,
                })
                .collect()
        };
        let code = "my class Foo { }\nmy class Bar { }\n";
        let (stmts, _) = crate::parser::parse_program(code).unwrap();
        let parsed = decl_ids(&stmts);
        assert_eq!(parsed.len(), 2);
        assert!(parsed.iter().all(|id| *id != 0), "parsed ids: {parsed:?}");

        let dir = tempdir("declid");
        let source = dir.join("test-declid.rakumod");
        fs::write(&source, code).unwrap();
        save_cached_unit(&source, &stmts, &ParseEffects::default());
        let loaded = decl_ids(&load_cached_unit(&source, None).unwrap().stmts);
        assert_eq!(loaded.len(), 2);
        assert!(loaded.iter().all(|id| *id != 0), "cached ids: {loaded:?}");
        assert_ne!(loaded[0], loaded[1], "each site keeps its own identity");

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn cache_invalidated_on_version_mismatch() {
        // A cache whose stored version no longer matches the current
        // interpreter_version() (as happens when the binary is rebuilt with
        // different parse/injection logic) must be rejected even when the
        // source file is byte-for-byte unchanged.
        let stmts = vec![Stmt::Say(vec![Expr::Literal(crate::ast::Literal::int(7))])];

        let dir = tempdir("version");
        let source = dir.join("test3.rakumod");
        {
            let mut f = fs::File::create(&source).unwrap();
            writeln!(f, "say 7;").unwrap();
        }

        // Write a cache entry by hand with a stale version stamp.
        let canonical = source.canonicalize().unwrap();
        let cdir = cache_dir().unwrap();
        let cache_file = cdir.join(format!("{}.bin", path_hash(&canonical)));
        let meta = CacheMetadata {
            source_path: canonical.to_string_lossy().into_owned(),
            mtime_nanos: source_mtime_nanos(&source).unwrap(),
            source_hash: source_content_hash(&source),
            version: "0.0.0+cf0+exe0".to_string(),
            effects: ParseEffects::default(),
        };
        let meta_bytes = bincode::serde::encode_to_vec(&meta, bincode::config::standard()).unwrap();
        let ast_bytes = bincode::serde::encode_to_vec(&stmts, bincode::config::standard()).unwrap();
        let mut data = Vec::new();
        data.extend_from_slice(CACHE_MAGIC);
        data.extend_from_slice(&(meta_bytes.len() as u32).to_le_bytes());
        data.extend_from_slice(&meta_bytes);
        data.extend_from_slice(&ast_bytes);
        private_files::write_private(&cache_file, &data).unwrap();

        // Stale version → cache must be rejected (and removed).
        assert!(load_cached_unit(&source, None).is_none());
        assert!(!cache_file.exists(), "stale cache file should be removed");

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn parse_effects_survive_the_round_trip() {
        // The whole point of the entry: a hit must be able to replay what the
        // skipped parse would have left in the parser's thread-locals.
        let stmts = vec![Stmt::Say(vec![Expr::Literal(crate::ast::Literal::int(1))])];
        let effects = ParseEffects {
            language_version: "6.e".to_string(),
            warnings: vec!["Potential difficulties:\n    Duplicate 'is export' trait".to_string()],
            type_names: vec!["time".to_string()],
            enum_type_names: vec!["RuleType".to_string()],
            enum_value_names: vec!["julian-day".to_string()],
            decl_docs: vec![crate::decl_doc::DocComment {
                doc: crate::decl_doc::DeclDoc {
                    leading: Some("documented".to_string()),
                    trailing: None,
                    ..Default::default()
                },
                wherefore_name: "&f".to_string(),
                key: "&f".to_string(),
                kind: crate::decl_doc::DocDeclKind::Sub,
                ..Default::default()
            }],
            parse_session: Some(1 << 63 | 7),
        };

        let dir = tempdir("effects");
        let source = dir.join("effects.rakumod");
        {
            let mut f = fs::File::create(&source).unwrap();
            writeln!(f, "use v6.e.PREVIEW; say 1;").unwrap();
        }

        save_cached_unit(&source, &stmts, &effects);
        let loaded = load_cached_unit(&source, None).expect("cache should return Some");
        assert_eq!(loaded.effects, effects);

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn entry_rejected_when_it_names_a_different_source() {
        // The cache file name is only a 64-bit hash of the path, so an entry has
        // to be able to prove it belongs to the file being loaded rather than
        // being trusted because it sits at the expected name.
        let stmts = vec![Stmt::Say(vec![Expr::Literal(crate::ast::Literal::int(3))])];

        let dir = tempdir("identity");
        let source = dir.join("identity.rakumod");
        {
            let mut f = fs::File::create(&source).unwrap();
            writeln!(f, "say 3;").unwrap();
        }

        save_cached_unit(&source, &stmts, &ParseEffects::default());
        assert!(load_cached_unit(&source, None).is_some());

        // Rewrite the entry claiming a different source path, as a path-hash
        // collision would produce.
        let canonical = source.canonicalize().unwrap();
        let cdir = cache_dir().unwrap();
        let cache_file = cdir.join(format!("{}.bin", path_hash(&canonical)));
        let meta = CacheMetadata {
            source_path: "/somewhere/else/Other.rakumod".to_string(),
            mtime_nanos: source_mtime_nanos(&source).unwrap(),
            source_hash: source_content_hash(&source),
            version: interpreter_version(),
            effects: ParseEffects::default(),
        };
        let meta_bytes = bincode::serde::encode_to_vec(&meta, bincode::config::standard()).unwrap();
        let ast_bytes = bincode::serde::encode_to_vec(&stmts, bincode::config::standard()).unwrap();
        let mut data = Vec::new();
        data.extend_from_slice(CACHE_MAGIC);
        data.extend_from_slice(&(meta_bytes.len() as u32).to_le_bytes());
        data.extend_from_slice(&meta_bytes);
        data.extend_from_slice(&ast_bytes);
        fs::write(&cache_file, &data).unwrap();

        assert!(
            load_cached_unit(&source, None).is_none(),
            "an entry naming another source must not be served"
        );

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn a_corrupt_entry_is_a_cache_miss_not_an_abort() {
        // Two mutsu processes writing the same entry used to share one
        // `<hash>.tmp` and rename a mixture of both encodings into place. The
        // reader then took a length prefix out of the middle of the other
        // process's bytes and handed it to bincode, which *allocates before it
        // can fail* — so the whole process died with
        // "memory allocation of 1784363464925575909 bytes failed", not the
        // clean `None` that `.ok()?` reads as. The temp file is unique per
        // process now; this pins the second half of the fix, that an entry which
        // is corrupt for any other reason still only costs a reparse.
        let stmts = vec![Stmt::Say(vec![Expr::Literal(crate::ast::Literal::int(11))])];

        let dir = tempdir("corrupt");
        let source = dir.join("corrupt.rakumod");
        {
            let mut f = fs::File::create(&source).unwrap();
            writeln!(f, "say 11;").unwrap();
        }

        save_cached_unit(&source, &stmts, &ParseEffects::default());
        assert!(
            load_cached_unit(&source, None).is_some(),
            "control: entry is valid"
        );

        let canonical = source.canonicalize().unwrap();
        let cache_file = cache_dir()
            .unwrap()
            .join(format!("{}.bin", path_hash(&canonical)));

        // Keep the magic bytes so the cheap header check passes, then hand the
        // metadata decoder a `String` whose bincode varint length prefix claims
        // ~1.7 exabytes -- the exact shape of the observed abort. In bincode 2's
        // varint encoding a leading 253 means "a u64 length follows", so this is
        // what a length prefix read out of the middle of unrelated bytes looks
        // like. It must be a *plausible* prefix: a byte that is not a valid
        // marker at all (0xFF) errors out before any allocation is attempted, so
        // it would not exercise the limit.
        let mut garbage = vec![253u8];
        garbage.extend_from_slice(&1_784_363_464_925_575_909u64.to_le_bytes());
        garbage.resize(64, 0);
        let mut data = Vec::new();
        data.extend_from_slice(CACHE_MAGIC);
        data.extend_from_slice(&(garbage.len() as u32).to_le_bytes());
        data.extend_from_slice(&garbage);
        data.extend_from_slice(&garbage);
        fs::write(&cache_file, &data).unwrap();

        assert!(
            load_cached_unit(&source, None).is_none(),
            "a corrupt entry must read as a cache miss"
        );

        let _ = fs::remove_dir_all(&dir);
    }

    #[test]
    fn concurrent_writers_do_not_share_a_temp_file() {
        // The bug in one line: `cache_file.with_extension("tmp")` is the same
        // path in every process. Whatever the temp name is now, it must carry
        // something process-unique.
        let dir = tempdir("tmpname");
        let source = dir.join("tmpname.rakumod");
        {
            let mut f = fs::File::create(&source).unwrap();
            writeln!(f, "say 13;").unwrap();
        }
        let canonical = source.canonicalize().unwrap();
        let cache_file = cache_dir()
            .unwrap()
            .join(format!("{}.bin", path_hash(&canonical)));

        let tmp = private_files::scratch_path(&cache_file);
        assert_ne!(tmp, private_files::scratch_path(&cache_file));
        assert_ne!(
            tmp,
            cache_file.with_extension("tmp"),
            "the temp name must not be shared across processes"
        );
        assert!(
            tmp.to_string_lossy()
                .contains(&std::process::id().to_string()),
            "the temp name must be process-unique, got {tmp:?}"
        );

        let _ = fs::remove_dir_all(&dir);
    }

    fn tempdir(suffix: &str) -> PathBuf {
        let mut path = std::env::temp_dir();
        path.push(format!(
            "mutsu-precomp-test-{}-{}",
            std::process::id(),
            suffix
        ));
        let _ = fs::create_dir_all(&path);
        TEST_CACHE_DIR.with(|cell| {
            *cell.borrow_mut() = Some(path.join("cache"));
        });
        path
    }
}

#[cfg(test)]
#[path = "precomp/ast_roundtrip_tests.rs"]
mod ast_roundtrip_tests;
