//! ADR-0019 D3-8a verification item V4: byte-parity between the new
//! main-pass `compile_method_body` compile and the registration-time
//! throwaway compile (`compile_method_def_in_place_with_dist`) it is meant
//! to replace bytecode from later (D3-8b/c). For each sample declaration,
//! the SOURCE-ORDER class/role decl plan's `compiled_routine_key` (looked
//! up post-compile, skipping the hoisted forward-reference shell which
//! this box's own optimization leaves keyless — see `add_class_decl_plan`'s
//! doc comment) must resolve to a `CompiledFunction` whose `code` is
//! `Debug`-identical to the `CompiledCode` the SAME source installs on the
//! registered `MethodDef` at runtime.

/// A nested closure/named-sub package is suffixed with a value minted from
/// the compile session (`Pkg::&<closure>/N`, `compiler/compile_session.rs`)
/// so sibling closures never collide. The two compiles this test pair
/// performs (a standalone `Compiler::compile` and a full `Interpreter::run`,
/// which itself compiles far more code — prelude/setting included —
/// before it reaches the fixture) run in different sessions, so the
/// value legitimately differs
/// between the two even when the compiled bytecode is otherwise
/// identical. Normalize it away before comparing, the same way the
/// fixtures below only exercise ONE nested-sub case rather than trying
/// to pin an exact counter value.
fn normalize_closure_ordinals(s: &str) -> String {
    let marker = "<closure>/";
    let mut out = String::with_capacity(s.len());
    let mut rest = s;
    while let Some(pos) = rest.find(marker) {
        out.push_str(&rest[..pos + marker.len()]);
        rest = &rest[pos + marker.len()..];
        let digits_end = rest
            .find(|c: char| !c.is_ascii_digit())
            .unwrap_or(rest.len());
        out.push('N');
        rest = &rest[digits_end..];
    }
    out.push_str(rest);
    out
}

/// `Symbol`'s `Debug` impl prints its raw intern-table index
/// (`Symbol(91: "foo")`), which is likewise a process-global allocation
/// order that differs between the two compiles this test pair performs
/// (see [`normalize_closure_ordinals`]) even when every interned STRING
/// is identical. Strip the numeric index, keeping only the quoted
/// content that actually carries meaning.
fn normalize_symbol_ids(s: &str) -> String {
    let marker = "Symbol(";
    let mut out = String::with_capacity(s.len());
    let mut rest = s;
    while let Some(pos) = rest.find(marker) {
        out.push_str(&rest[..pos + marker.len()]);
        rest = &rest[pos + marker.len()..];
        let digits_end = rest
            .find(|c: char| !c.is_ascii_digit())
            .unwrap_or(rest.len());
        if rest[digits_end..].starts_with(": ") {
            rest = &rest[digits_end + 2..];
        } else {
            // Not the `Symbol(NNN: "...")` Debug shape after all — leave
            // the digits (if any) untouched.
            out.push_str(&rest[..digits_end]);
            rest = &rest[digits_end..];
        }
    }
    out.push_str(rest);
    out
}

/// An instance value baked directly into bytecode as a `LoadConst`
/// (e.g. the `X::Placeholder::Block` this box's own placeholder-die
/// bodies embed) carries a process-wide auto-incrementing identity `id`
/// field in its `Debug` output — assigned at construction time, so it
/// differs between the two independent `Value::make_instance` calls this
/// test pair's main-pass and runtime-registration compiles each make,
/// exactly like [`normalize_symbol_ids`]/[`normalize_closure_ordinals`]
/// already normalize away for the same reason. Only matches a genuine
/// `id: NNN` field (word-boundary-guarded so it cannot clip the tail of
/// an unrelated field name).
fn normalize_instance_ids(s: &str) -> String {
    let marker = "id: ";
    let mut out = String::with_capacity(s.len());
    let mut rest = s;
    while let Some(pos) = rest.find(marker) {
        let boundary_ok = rest[..pos]
            .chars()
            .next_back()
            .is_none_or(|c| !c.is_alphanumeric() && c != '_');
        out.push_str(&rest[..pos + marker.len()]);
        rest = &rest[pos + marker.len()..];
        if !boundary_ok {
            continue;
        }
        let digits_end = rest
            .find(|c: char| !c.is_ascii_digit())
            .unwrap_or(rest.len());
        if digits_end > 0 {
            out.push('N');
            rest = &rest[digits_end..];
        }
    }
    out.push_str(rest);
    out
}

/// An instance's attribute map (`InstanceAttrs`) is backed by an
/// `FxHashMap`, whose iteration/`Debug` order is a function of each
/// key's `Symbol` hash — which, per [`normalize_symbol_ids`]'s doc
/// comment, differs between the two independent compiles this test
/// pair performs even for an identically-ordered sequence of
/// `attrs.insert(...)` calls (each compile interns symbols against a
/// different global table state, landing the *same* string in a
/// *different* bucket). Normalizing the printed `Symbol(...)` text
/// alone (`normalize_symbol_ids`) does not fix this: the order was
/// already baked in before formatting. Find each `extra: { ... }` block
/// and sort its top-level `Key: Value` entries lexically so the
/// comparison is order-independent, mirroring what a real `AttrMap`
/// (semantically a set of key/value pairs, not an ordered list) should
/// be compared as.
/// The compilation unit a chunk belongs to (ADR-0106 Slice 0,
/// `CompiledCode::source_file`, and `CompiledFunction::source_file`
/// beside it) is not bytecode: it records where the unit came from, and
/// this test pair's two sides come from different places BY
/// CONSTRUCTION. The main-pass side compiles a bare string with no unit
/// around it (`None`); the runtime side runs the same string as a
/// program, whose unit is the interpreter's `?FILE` (`<unknown>` for an
/// `Interpreter` with no program path). Normalizing it away keeps the
/// assertion on the thing it is about — the emitted code — exactly like
/// [`normalize_symbol_ids`]/[`normalize_instance_ids`] do for their own
/// construction-order artifacts.
fn normalize_source_file(s: &str) -> String {
    let markers = ["source_file: ", "source_file_sym_cache: OnceLock("];
    let mut out = String::with_capacity(s.len());
    let mut rest = s;
    while let Some((pos, marker)) = markers
        .iter()
        .filter_map(|m| rest.find(m).map(|pos| (pos, *m)))
        .min_by_key(|(pos, _)| *pos)
    {
        out.push_str(&rest[..pos]);
        out.push_str(marker);
        rest = &rest[pos + marker.len()..];
        // Consume the value: `None`, or a `Some(...)` whose parentheses
        // nest (`Some(Symbol(91: "x"))`, `Some("x")`).
        if let Some(tail) = rest.strip_prefix("None") {
            out.push_str("<unit>");
            rest = tail;
            continue;
        }
        let Some(after_some) = rest.strip_prefix("Some(") else {
            // Not a shape this normalizer understands — leave it alone
            // rather than guessing, so a future field change fails loudly.
            continue;
        };
        let mut depth = 1i32;
        let mut end = None;
        for (i, c) in after_some.char_indices() {
            match c {
                '(' => depth += 1,
                ')' => {
                    depth -= 1;
                    if depth == 0 {
                        end = Some(i);
                        break;
                    }
                }
                _ => {}
            }
        }
        match end {
            Some(i) => {
                out.push_str("<unit>");
                rest = &after_some[i + 1..];
            }
            None => continue,
        }
    }
    out.push_str(rest);
    out
}

/// Sort the hash-backed `extra` entries in derived `AttrMap` debug output.
/// Their order depends on the process-global symbol ids, so it must not
/// affect the byte-parity comparison.
fn normalize_attr_map_order(s: &str) -> String {
    let marker = "extra: {";
    let mut out = String::with_capacity(s.len());
    let mut rest = s;
    while let Some(pos) = rest.find(marker) {
        out.push_str(&rest[..pos + marker.len()]);
        rest = &rest[pos + marker.len()..];
        // Scan to the matching `}`, tracking nesting depth over every
        // bracket kind that can appear in a Debug-formatted `Value`.
        let mut depth = 0i32;
        let mut end = None;
        for (i, c) in rest.char_indices() {
            if c == '}' && depth == 0 {
                end = Some(i);
                break;
            }
            match c {
                '{' | '(' | '[' => depth += 1,
                '}' | ')' | ']' => depth -= 1,
                _ => {}
            }
        }
        let Some(end) = end else {
            // No matching close found (shouldn't happen for well-formed
            // Debug output) -- leave the rest untouched rather than panic.
            out.push_str(rest);
            return out;
        };
        let body = &rest[..end];
        let mut entries: Vec<&str> = Vec::new();
        let mut entry_start = 0usize;
        let mut depth = 0i32;
        let bytes = body.as_bytes();
        let mut i = 0usize;
        while i < body.len() {
            match bytes[i] {
                b'{' | b'(' | b'[' => depth += 1,
                b'}' | b')' | b']' => depth -= 1,
                b',' if depth == 0 => {
                    entries.push(body[entry_start..i].trim());
                    entry_start = i + 1;
                }
                _ => {}
            }
            i += 1;
        }
        let last = body[entry_start..].trim();
        if !last.is_empty() {
            entries.push(last);
        }
        entries.sort_unstable();
        out.push_str(&entries.join(", "));
        out.push('}');
        rest = &rest[end + 1..];
    }
    out.push_str(rest);
    out
}

#[test]
fn attr_map_debug_normalizer_sorts_extra_fields() {
    let input = r#"AttrMap { extra: {Symbol(2: "placeholder"): Str("@_"), Symbol(1: "message"): Str("error")} }"#;
    let expected = r#"AttrMap { extra: {Symbol(1: "message"): Str("error"), Symbol(2: "placeholder"): Str("@_")} }"#;
    assert_eq!(normalize_attr_map_order(input), expected);
}

/// Compile `source` two ways and return `(Debug of the main-pass
/// compiled method body's CompiledCode, Debug of the runtime-registered
/// MethodDef's CompiledCode)` for `method_name` on `type_name` (a class
/// or role name). Panics with a descriptive message if either side
/// cannot find the declaration — a test-fixture bug, not a parity
/// failure, so it must not silently report "equal".
fn compiled_code_pair(source: &str, type_name: &str, method_name: &str) -> (String, String) {
    // Main-pass side: parse + compile, then find the SOURCE-ORDER class
    // or role decl plan (the hoisted shell's method_decls are all
    // `None` by this box's own optimization, so the first plan with a
    // `Some` key for this method is unambiguously the real one).
    let (stmts, _) = crate::parse_dispatch::parse_source(source).expect("fixture source parses");
    let (code, compiled_fns) = crate::compiler::Compiler::new().compile(&stmts);
    let key = code
        .class_decl_plans
        .iter()
        .filter(|p| p.name.as_str() == type_name)
        .find_map(|p| {
            p.method_decls
                .iter()
                .find(|m| m.name.as_str() == method_name && m.compiled_routine_key.is_some())
                .and_then(|m| m.compiled_routine_key)
        })
        .or_else(|| {
            code.role_decl_plans
                .iter()
                .filter(|p| p.name.as_str() == type_name)
                .find_map(|p| {
                    p.method_decls
                        .iter()
                        .find(|m| {
                            m.name.as_str() == method_name && m.compiled_routine_key.is_some()
                        })
                        .and_then(|m| m.compiled_routine_key)
                })
        })
        .unwrap_or_else(|| {
            panic!(
                "no compiled_routine_key found for {type_name}::{method_name} \
                 (declaration plan missing or method name mismatched)"
            )
        });
    let compiled_fn = compiled_fns.get(&key).unwrap_or_else(|| {
        panic!(
            "compiled_routine_key for {type_name}::{method_name} did not resolve in compiled_fns"
        )
    });
    let main_pass_debug = format!("{:?}", compiled_fn.code);

    // Runtime side: actually run the same source (declares the type,
    // which eagerly compiles every method body — `compile_class_methods`
    // / `compile_role_methods` run right after `RegisterClass/Role`) and
    // read the installed `MethodDef::compiled_code` back out.
    let mut interp = crate::runtime::Interpreter::new();
    interp
        .run(source)
        .unwrap_or_else(|e| panic!("fixture source runs: {e:?}"));
    let registry = interp.types.registry();
    let overloads = registry.get_method_overloads_with_role_fallback(type_name, method_name);
    let runtime_code = overloads
        .as_ref()
        .and_then(|defs| defs.first())
        .and_then(|def| def.compiled_code.as_ref())
        .unwrap_or_else(|| panic!("no registered compiled_code for {type_name}::{method_name}"));
    let runtime_debug = format!("{runtime_code:?}");
    let normalize = |s: &str| {
        normalize_source_file(&normalize_attr_map_order(&normalize_instance_ids(
            &normalize_symbol_ids(&normalize_closure_ordinals(s)),
        )))
    };
    (normalize(&main_pass_debug), normalize(&runtime_debug))
}

#[test]
fn plain_method_byte_parity() {
    let source = "class Animal { method speak { 'generic sound' } }";
    let (main_pass, runtime) = compiled_code_pair(source, "Animal", "speak");
    assert_eq!(main_pass, runtime);
}

#[test]
fn submethod_with_attribute_bind_byte_parity() {
    let source = "class Point { has $.x; has $.y; submethod BUILD(:$!x, :$!y) { } }";
    let (main_pass, runtime) = compiled_code_pair(source, "Point", "BUILD");
    assert_eq!(main_pass, runtime);
}

#[test]
fn typed_param_method_byte_parity() {
    let source = "class Greeter { method greet(Str $name) { \"hi $name\" } }";
    let (main_pass, runtime) = compiled_code_pair(source, "Greeter", "greet");
    assert_eq!(main_pass, runtime);
}

/// Verification item V1: registration substitutes `::?CLASS` in a
/// param's `type_constraint` string with the resolved class name before
/// building the installed `MethodDef` (`class_body_method_decl`), so the
/// runtime side's `compile_method_def_in_place_with_dist` compiles from
/// `param_defs` with the constraint already rewritten to `"Box"`. This
/// box's `compile_method_body` deliberately does NOT perform that
/// substitution (design decision 3) — it compiles straight from the raw
/// `"::?CLASS"` constraint. Byte-parity holding here is the empirical
/// confirmation that a type-constraint STRING is bind-time-only data
/// `compile_routine_closure_body` never bakes into opcodes.
#[test]
fn class_pseudo_type_constraint_substitution_does_not_affect_bytecode() {
    let source = "class Box { method store(::?CLASS $other) { 1 } }";
    let (main_pass, runtime) = compiled_code_pair(source, "Box", "store");
    assert_eq!(main_pass, runtime);
}

/// Verification item V3: `$?DISTRIBUTION` bakes `Compiler::current_distribution`
/// directly into the compiled body as a `LoadConst` (`expr_helpers.rs`),
/// so it is the most direct probe available for whether
/// `Interpreter::resolve_package_distribution` (the runtime side's
/// derivation, `compile_class_methods`/`compile_role_methods`) and the
/// main-pass compiler's `current_distribution` field ever disagree for a
/// class/role declared in its own compilation unit — the only case
/// D3-8a computes a key for. A plain in-memory fixture carries no
/// META6.json, so both sides resolve to `Nil` here either way; this
/// pins the baseline (no divergence when there is nothing to diverge
/// over) while the fuller claim — that the two derivations track the
/// same value even when a real distribution IS loaded — rests on
/// reading `resolve_package_distribution`'s package-prefix walk and
/// confirming it always terminates at the same "this compilation unit's
/// own distribution" value the compiler was seeded with (see the D3-8a
/// PR description's V3 writeup) rather than on a filesystem-backed test.
#[test]
fn distribution_pseudo_var_byte_parity() {
    let source = "class Meta { method dist { $?DISTRIBUTION } }";
    let (main_pass, runtime) = compiled_code_pair(source, "Meta", "dist");
    assert_eq!(main_pass, runtime);
}

#[test]
fn multi_method_byte_parity() {
    let source = "class Eater {
        multi method eat(Int $n) { \"eating $n\" }
        multi method eat(Str $s) { \"eating $s\" }
    }";
    let (main_pass, runtime) = compiled_code_pair(source, "Eater", "eat");
    assert_eq!(main_pass, runtime);
}

#[test]
fn is_hidden_class_method_byte_parity() {
    // `is hidden` suppresses the implicit `*%_` (effective_method_param_defs's
    // `class_is_hidden` gate) — cover that branch explicitly.
    let source = "class Hush is hidden { method quiet { 1 } }";
    let (main_pass, runtime) = compiled_code_pair(source, "Hush", "quiet");
    assert_eq!(main_pass, runtime);
}

#[test]
fn auto_positional_slurpy_method_byte_parity() {
    // No explicit signature but reads bare `@_` directly -> Raku methods
    // never get an implicit `*@_` (unlike subs), so the class-body
    // walker swaps in the synthetic die-only body
    // (`needs_direct_positional_placeholder_die`) on both the main-pass
    // and runtime-registration sides.
    let source = "class Sink { method drain { @_.elems } }";
    let (main_pass, runtime) = compiled_code_pair(source, "Sink", "drain");
    assert_eq!(main_pass, runtime);
}

#[test]
fn method_with_nested_sub_byte_parity() {
    let source = "class Nested { method outer { my sub helper { 1 }; helper() } }";
    let (main_pass, runtime) = compiled_code_pair(source, "Nested", "outer");
    assert_eq!(main_pass, runtime);
}

#[test]
fn role_method_byte_parity() {
    // Role methods never get the class walker's auto-`@_` insertion and
    // always pass `is_hidden: false` — cover the role-side branch.
    let source = "role Greeter2 { method hello { 'hello' } }
                   class UsesGreeter does Greeter2 { }";
    let (main_pass, runtime) = compiled_code_pair(source, "Greeter2", "hello");
    assert_eq!(main_pass, runtime);
}

#[test]
fn role_method_auto_positional_slurpy_not_applied() {
    // A role method body reading bare `@_` must NOT get an auto-inserted
    // `*@_` (unlike the class-body walker) — mirrors
    // `role_body_method_decl` never calling `auto_signature_uses`.
    let source = "role Passthru { method relay { @_.elems } }
                   class UsesPassthru does Passthru { }";
    let (main_pass, runtime) = compiled_code_pair(source, "Passthru", "relay");
    assert_eq!(main_pass, runtime);
}
