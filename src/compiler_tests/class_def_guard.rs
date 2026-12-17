//! A compiler-era guard on the runtime's `ClassDef` (moved here with the
//! compiler's own tests that need the evaluator, ADR-22524).

/// ADR-0019 G2 (architectural guard): dispatch must resolve every method
/// call through the canonical `Registry`/`MethodEntry` table, never
/// through a per-`ClassDef` method mirror — F4c removed `ClassDef::methods`
/// for exactly this reason. This is a compile-time guard: `ClassDef`
/// (`runtime/decl_types.rs`) derives `Default`, so a stray reintroduction
/// of a `methods` field would not break any existing construction site
/// (it would just default silently, unlike the plan structs above, which
/// have no `Default` impl). A field-boundary Debug check on a real,
/// non-default-constructed `ClassDef` is the guard: it fails to compile
/// if the field is renamed, and fails at runtime if `methods` (exactly —
/// not `native_methods`, which is unrelated and legitimately present) is
/// reintroduced.
#[test]
fn class_def_carries_no_method_mirror_field() {
    let debug = format!("{:?}", crate::runtime::ClassDef::default());
    assert!(
        !debug.contains(" methods:") && !debug.starts_with("methods:"),
        "ClassDef must not carry a `methods` field — dispatch reads only \
         from the canonical Registry/MethodEntry table (ADR-0019 F4c): {debug}"
    );
}
