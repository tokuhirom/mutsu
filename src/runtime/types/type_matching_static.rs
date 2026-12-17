use super::*;

use crate::runtime::utils::{has_bracket, split_once_bracket};

impl Interpreter {

    /// A sized Blob/Buf constraint checks the buffer's type, never its contents.
    /// Plain `Buf` has the `Blob[uint8]` role but not the `Buf[uint8]` role.
    // Cost: O(n), n = class and type-argument name lengths.
    pub(crate) fn parametric_blob_buf_instance_matches(
        base: &str,
        inner: &str,
        class: &str,
    ) -> bool {
        let class = match class {
            "blob8" | "utf8" => "Blob[uint8]",
            "blob16" | "utf16" => "Blob[uint16]",
            "blob32" | "utf32" => "Blob[uint32]",
            "blob64" => "Blob[uint64]",
            "buf8" => "Buf[uint8]",
            "buf16" => "Buf[uint16]",
            "buf32" => "Buf[uint32]",
            "buf64" => "Buf[uint64]",
            "Buf" if base == "Blob" => "Buf[uint8]",
            other => other,
        };
        let Some((class_base, class_inner)) = split_once_bracket(class) else {
            return false;
        };
        let Some(class_inner) = class_inner.strip_suffix(']') else {
            return false;
        };
        (class_base == base || (base == "Blob" && class_base == "Buf"))
            && class_inner == inner
    }

    /// `constraint`, a parameterization (`Box[P]`), with its bare base
    /// replaced by the package alias an import gave it
    /// (`ParamRoleExporter::Box[P]`), when there is one.
    // Cost: O(|constraint|) plus one alias lookup.
    pub(crate) fn parameterized_package_alias(&self, constraint: &str) -> Option<String> {
        let (base, args) = split_once_bracket(constraint)?;
        if base.is_empty() || crate::qualified::is_qualified_str(base) {
            return None;
        }
        let aliased = self.package_type_alias(base)?;
        Some(format!("{aliased}[{args}"))
    }

    pub(crate) fn type_matches(constraint: &str, value_type: &str) -> bool {
        if constraint == "Mu" {
            return true;
        }
        if constraint == "Any" {
            // Junction and Mu are direct subtypes of Mu, not Any
            return !matches!(value_type, "Junction" | "Mu");
        }
        if constraint == value_type {
            return true;
        }
        // A parameterized type is-a its base type: `CArray[uint8] ~~ CArray`,
        // `Array[Int] ~~ Array`, `Pointer[uint16] ~~ Pointer`. The base name is
        // the type; the parameterization only narrows it. (The reverse is not
        // true — a bare `CArray` value does not satisfy `CArray[uint8]` — and the
        // parameterized-vs-parameterized comparison is handled by the callers
        // that know how to match the inner types.)
        if !has_bracket(constraint)
            && let Some((value_base, _)) = split_once_bracket(value_type)
            && value_base == constraint
        {
            return true;
        }
        // `Set`/`SetHash` (and the Bag/Mix pairs) are SIBLINGS under `Any`, not
        // a class and its subclass: `Set.new("a") ~~ SetHash` is False in
        // rakudo, in both directions. mutsu spells the mutable/immutable
        // distinction as a `bool` inside one `Value` variant, and
        // `value_type_name` already reads it — so the exact name comparison
        // above is the whole rule and no bridge belongs here. What the two
        // spellings DO share is the roles they do.
        if constraint == "Setty" && matches!(value_type, "Set" | "SetHash") {
            return true;
        }
        if constraint == "Baggy" && matches!(value_type, "Bag" | "BagHash" | "Mix" | "MixHash") {
            return true;
        }
        if constraint == "Mixy" && matches!(value_type, "Mix" | "MixHash") {
            return true;
        }
        // `QuantHash` is the role `Setty`/`Baggy`/`Mixy` all do, so every one
        // of the six spellings satisfies it.
        if constraint == "QuantHash"
            && matches!(
                value_type,
                "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
            )
        {
            return true;
        }
        // Metamodel:: is an alias for Perl6::Metamodel::
        if constraint.starts_with("Metamodel::") {
            let full = format!("Perl6::{}", constraint);
            if full == value_type {
                return true;
            }
        }
        if value_type.starts_with("Metamodel::") {
            let full = format!("Perl6::{}", value_type);
            if full == constraint {
                return true;
            }
        }
        // The one subclass among the built-in metaclasses: `GrammarHOW is
        // ClassHOW` (`Metamodel::GrammarHOW.^mro`), so a grammar's HOW takes
        // a trait's `when Metamodel::ClassHOW` arm (AttrX::Mooish, #14154).
        fn bare_metaclass(name: &str) -> &str {
            name.strip_prefix("Perl6::").unwrap_or(name)
        }
        if bare_metaclass(constraint) == "Metamodel::ClassHOW"
            && bare_metaclass(value_type) == "Metamodel::GrammarHOW"
        {
            return true;
        }
        // A built-in meta-object does the metaroles Rakudo composes into its
        // class (`$type.HOW ~~ Metamodel::Naming`).
        if constraint.contains("Metamodel::")
            && super::metamodel_how_roles::how_does_metarole(value_type, constraint)
        {
            return true;
        }
        // Native type aliases: num -> Num, int -> Int, str -> Str
        if constraint == "num" && value_type == "Num" {
            return true;
        }
        if constraint == "int" && value_type == "Int" {
            return true;
        }
        if constraint == "atomicint" && value_type == "Int" {
            return true;
        }
        if constraint == "str"
            && matches!(
                value_type,
                "Str" | "IntStr" | "NumStr" | "RatStr" | "ComplexStr" | "ObjAt" | "ValueObjAt"
            )
        {
            // `ObjAt` (a `.WHICH` result) unboxes to a native string in rakudo
            // (`my str $k = 1.WHICH` works), so `str` accepts it.
            return true;
        }
        // Native integer types match Int values -- and Bool, which `does Int`
        // (`enum Bool does Int`), so `my int $x = 3 >= 2` stores 1 like raku.
        if crate::runtime::native_types::is_native_int_type(constraint)
            && matches!(value_type, "Int" | "Bool")
        {
            return true;
        }
        // Native float types (num32, num64) are subtypes of Num
        if constraint == "Num" && matches!(value_type, "num32" | "num64" | "num") {
            return true;
        }
        if matches!(constraint, "num32" | "num64") && value_type == "Num" {
            return true;
        }
        // Native str type is a subtype of Str
        if constraint == "Str" && value_type == "str" {
            return true;
        }
        // Numeric hierarchy: Int is a Numeric, Num is a Numeric.
        // `Instant`/`Duration` belong here too -- rakudo's are `Cool` types that
        // `does Real` (`Instant.^mro` is `((Instant) (Cool) (Any) (Mu))`), so
        // `now ~~ Numeric` is True. Leaving them out meant an `is-approx $a, $b`
        // over two Instants matched none of `Test.rakumod`'s
        // `is-approx(Numeric, Numeric, ...)` candidates and fell through to
        // mutsu's native provider, which keeps its own counter -- the test count
        // reset mid-file (roast/S28-named-variables/init-instant.t).
        if constraint == "Numeric"
            && matches!(
                value_type,
                "Int"
                    | "Num"
                    | "Rat"
                    | "FatRat"
                    | "Complex"
                    | "Bool"
                    | "UInt"
                    | "Instant"
                    | "Duration"
            )
        {
            return true;
        }
        if constraint == "Real"
            && matches!(
                value_type,
                "Int" | "Num" | "Rat" | "FatRat" | "Bool" | "UInt" | "Instant" | "Duration"
            )
        {
            return true;
        }
        // Rational role: Rat and FatRat do Rational[Int,Int]
        if constraint == "Rational" && matches!(value_type, "Rat" | "FatRat") {
            return true;
        }
        // Native integer/num types do Real and Numeric
        if constraint == "Real"
            && (crate::runtime::native_types::is_native_int_type(value_type)
                || matches!(value_type, "num" | "num32" | "num64"))
        {
            return true;
        }
        if constraint == "Numeric"
            && (crate::runtime::native_types::is_native_int_type(value_type)
                || matches!(value_type, "num" | "num32" | "num64"))
        {
            return true;
        }
        // Native str type does Stringy
        if constraint == "Stringy" && value_type == "str" {
            return true;
        }
        if constraint == "Dateish" && matches!(value_type, "Date" | "DateTime") {
            return true;
        }
        // Bool is a subtype of Int in Raku's type hierarchy
        // UInt is a subset of Int
        if constraint == "Int" && matches!(value_type, "Bool" | "UInt") {
            return true;
        }
        // ...so a `UInt` type object is whatever an `Int` is (`UInt ~~ Cool`).
        if value_type == "UInt" && constraint != "UInt" && Self::type_matches(constraint, "Int") {
            return true;
        }
        // `Cool` (and any other catalog ancestor or role) comes from the
        // builtin type catalog, the one ancestry oracle (ADR-0051 P2), not
        // from a per-consumer allowlist: `Seq`, `Nil`, `Match`, `IO::Path`,
        // the allomorphs, ... are `Cool` exactly when Rakudo says so. A
        // parameterized constraint (`Positional[Int]`) narrows past what the
        // catalog's role names record, so it is left to the callers that
        // compare the type arguments.
        if !has_bracket(constraint)
            && crate::builtin_types::ancestry::builtin_type_is_a(value_type, constraint)
        {
            return true;
        }
        if constraint == "Stringy"
            && matches!(
                value_type,
                "Str"
                    | "Buf"
                    | "Blob"
                    | "utf8"
                    | "utf16"
                    | "buf8"
                    | "buf16"
                    | "buf32"
                    | "buf64"
                    | "blob8"
                    | "blob16"
                    | "blob32"
                    | "blob64"
            )
        {
            return true;
        }
        // `WhateverCode` is a `Code` but not a `Block` (rakudo MRO:
        // WhateverCode, Code, Any, Mu), so `Block` does not admit it.
        if matches!(constraint, "Callable" | "Code")
            && value_type == "WhateverCode"
        {
            return true;
        }
        if matches!(constraint, "Callable" | "Code" | "Block")
            && matches!(
                value_type,
                "Sub" | "Routine" | "Method" | "Block" | "Regex"
            )
        {
            return true;
        }
        if constraint == "Routine" && matches!(value_type, "Sub" | "Method" | "Routine") {
            return true;
        }
        if constraint == "Variable" && matches!(value_type, "Scalar" | "Array" | "Hash" | "Sub") {
            return true;
        }
        // Exception hierarchy: the X::* types are subtypes of Exception, but
        // for the few whose catalogue row descends from `Any` directly.
        if constraint == "Exception"
            && (value_type.starts_with("X::")
                || value_type.starts_with("CX::")
                || value_type == "Exception")
            && !crate::runtime::builtin_class_catalogue::is_non_exception_x_class(value_type)
        {
            return true;
        }
        // Role-like type relationships
        if constraint == "Positional"
            && matches!(
                value_type,
                "Array" | "List" | "Slip" | "Range" | "Buf" | "Blob" | "array" | "IO::Path::Parts"
            )
        {
            // The bare native `array` type (and its parameterized form
            // `array[int]`, whose base name is `array`) does Positional.
            return true;
        }
        // IO::Path::Parts does Positional, Associative and Iterable.
        if constraint == "Iterable" && value_type == "IO::Path::Parts" {
            return true;
        }
        // Array is-a List in Raku type hierarchy (and Slip is-a List). A Seq
        // is neither a List nor Positional -- it binds to an `@` parameter
        // through PositionalBindFailover instead (`(1,2).Seq ~~ List` is
        // False in rakudo, and a `--> List(Seq)` return must coerce it).
        // The native `array` is not a List: its MRO is `array, Cool, Any, Mu`.
        if constraint == "List" && matches!(value_type, "Array" | "List" | "Slip") {
            return true;
        }
        if constraint == "Associative"
            && matches!(
                value_type,
                "Hash"
                    | "Map"
                    | "Pair"
                    | "Bag"
                    | "BagHash"
                    | "Set"
                    | "SetHash"
                    | "Mix"
                    | "MixHash"
                    | "QuantHash"
                    | "IO::Path::Parts"
            )
        {
            return true;
        }
        // Map: a Hash IS-A Map in Raku's type hierarchy (Hash subclasses Map), so
        // a Hash value satisfies a `Map` / `Map:D` constraint. Only Hash (and Map
        // itself, matched by the exact-name check above) — NOT Pair/Set/Bag/Mix,
        // which do Associative but are not Map subtypes.
        if constraint == "Map" && matches!(value_type, "Hash") {
            return true;
        }
        // Buf/Blob type hierarchy:
        // Blob is the immutable base; Buf extends Blob (mutable)
        // utf8 is a subtype of Blob
        // buf8/buf16/buf32/buf64 are subtypes of Buf (and transitively Blob)
        // blob8/blob16/blob32/blob64 are subtypes of Blob
        if constraint == "Blob"
            && matches!(
                value_type,
                "Buf"
                    | "utf8"
                    | "utf16"
                    | "buf8"
                    | "buf16"
                    | "buf32"
                    | "buf64"
                    | "blob8"
                    | "blob16"
                    | "blob32"
                    | "blob64"
            )
        {
            return true;
        }
        if constraint == "Buf" && matches!(value_type, "buf8" | "buf16" | "buf32" | "buf64") {
            return true;
        }
        // Sized native buffer constraints. A `blobN` (`Blob[uintN]`) constraint
        // matches any buffer value whose element width is N — including a plain
        // `Buf` (which is `Buf[uint8]`, so `Buf ~~ blob8`) and `utfN` encodings
        // (`utf16 ~~ blob16`). This is what MIME::Base64's binary path needs
        // (`my blob8 $b = pack(...)`, `my blob16 $u = $s.encode('UTF-16')`). A
        // `bufN` constraint is the mutable parameterized type and matches only an
        // explicitly-sized buffer (a plain `Buf` is NOT `buf8`, matching raku).
        if let Some((c_mutable, c_width)) = Self::sized_buf_constraint(constraint) {
            if let Some(v_width) = Self::buf_value_width(value_type, c_mutable) {
                return v_width == c_width;
            }
            return false;
        }
        // IO role: IO::Path and IO::Special do the IO role (IO::Handle does not).
        constraint == "IO" && matches!(value_type, "IO::Path" | "IO::Special")
    }

    /// Parse a sized native buffer constraint into `(mutable, width_bits)`.
    /// `buf8`/`buf16`/… are mutable (`Buf[uintN]`); `blob8`/… are immutable
    /// (`Blob[uintN]`). Returns `None` for non-sized constraints.
    fn sized_buf_constraint(constraint: &str) -> Option<(bool, u16)> {
        let (mutable, rest) = if let Some(r) = constraint.strip_prefix("buf") {
            (true, r)
        } else {
            let r = constraint.strip_prefix("blob")?;
            (false, r)
        };
        match rest {
            "8" => Some((mutable, 8)),
            "16" => Some((mutable, 16)),
            "32" => Some((mutable, 32)),
            "64" => Some((mutable, 64)),
            _ => None,
        }
    }

    /// The element width (in bits) of a buffer-typed value, or `None` if the
    /// value is not a buffer that satisfies a constraint of the given mutability.
    /// A `blobN` constraint (`require_mutable == false`) accepts any buffer of
    /// matching width; a `bufN` constraint (`require_mutable == true`) accepts
    /// only an explicitly-sized mutable buffer (not a plain `Buf`/`utfN`).
    fn buf_value_width(value_type: &str, require_mutable: bool) -> Option<u16> {
        // Explicitly-sized parameterized buffers (`Buf[uint16]`, `Blob[uint8]`).
        if let Some(inner) = value_type
            .strip_prefix("Buf[")
            .or_else(|| value_type.strip_prefix("Blob["))
            .and_then(|s| s.strip_suffix(']'))
        {
            return match inner {
                "uint8" | "int8" => Some(8),
                "uint16" | "int16" => Some(16),
                "uint32" | "int32" => Some(32),
                "uint64" | "int64" => Some(64),
                _ => None,
            };
        }
        if let Some((mutable, width)) = Self::sized_buf_constraint(value_type) {
            if require_mutable && !mutable {
                return None;
            }
            return Some(width);
        }
        if require_mutable {
            // A `bufN` constraint only matches explicitly-sized mutable buffers.
            return None;
        }
        // Role-based widths for a `blobN` constraint: a plain `Buf` is
        // `Buf[uint8]`, and `utfN` encodings are `Blob[uintN]`.
        match value_type {
            "Buf" | "utf8" => Some(8),
            "utf16" => Some(16),
            "utf32" => Some(32),
            _ => None,
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `type_name` names a registered class whose MRO does not reach
    /// the core `Any` (`class M is Mu`): its type object is then no `Any`,
    /// although `type_matches` answers `Any` for every type name (#18804).
    /// `false` when the program declares its own `Any`.
    // Cost: O(1) expected for a name that is not a registered class; else
    // O(d), d = MRO length (the MRO is cached per class).
    pub(crate) fn class_type_object_outside_any(&self, type_name: &str) -> bool {
        if self.user_declared_classes.contains("Any")
            || !self.registry().classes.contains_key(type_name)
        {
            return false;
        }
        // A built-in class registered at start-up (`Exception`, `X::AdHoc`)
        // carries a truncated MRO that stops before `Any, Mu`: only a chain
        // that reaches `Mu` without `Any` is outside `Any` (the rule
        // `Registry::compute_class_mro` applies too).
        let mro = self.class_mro(type_name);
        mro.iter().any(|c| *c == crate::sym!("Mu")) && !mro.iter().any(|c| *c == crate::sym!("Any"))
    }
}
