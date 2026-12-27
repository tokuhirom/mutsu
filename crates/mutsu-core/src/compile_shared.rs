//! Name tables and pure helpers that both the compiler and the runtime read.
//! They name nothing above the bytecode, so they live here, where both can
//! reach them (ADR-22524 D3).

use crate::ast::ParamDef;
use crate::value::{Value, ValueView};

/// The lowercase names mutsu applies as positional run-time state. Any other lowercase name is an ordinary
/// module that happens to be spelled like a pragma (`use vars <$x @y>`, whose
/// `sub EXPORT` a later BEGIN observes), so it is a BEGIN-time load.
// Cost: O(1), a fixed set of names compared against one string.
pub fn is_known_pragma_name(module: &str) -> bool {
    matches!(
        module,
        "strict"
            | "fatal"
            | "soft"
            | "nqp"
            | "isms"
            | "oo"
            | "class"
            | "experimental"
            | "customtrait"
            | "warnings"
            | "worries"
            | "precompilation"
            | "trace"
            | "internals"
            | "variables"
            | "attributes"
            | "dynamic-scope"
            | "newline"
    )
}

/// The built-in roles mutsu models natively rather than as a registered
/// `RoleDef`. They are still roles: in Rakudo each carries a
/// `ParametricRoleGroupHOW`, is composable with `but`/`does`, and shows up in
/// a mixed value's `+{...}` name suffix. This is the single list every
/// "is this name a role?" site consults; before it existed the
/// `but`-composition path and the `but`-on-a-type-object error path each kept
/// their own copy and disagreed, which is why `%h but Associative[Int,Int]`
/// died as "non-composable".
///
/// Some of these names ALSO have a real `RoleDef` in the registry (`Iterable`,
/// `Iterator`, `Dateish`, ... are pre-registered by the prelude). Listing them
/// here anyway is deliberate: every consumer ORs the two sources, so the list
/// can be read as "the complete set of core role names" without a caller having
/// to know which half of the model any given one lives in. `.HOW` reporting
/// (`methods_introspect`) and the class-header `does` validation both consult it
/// for exactly that reason — before they did, `Blob.HOW` said `ClassHOW` and
/// `class C does PositionalBindFailover {}` died as `X::InvalidType`.
pub const BUILTIN_ROLE_NAMES: &[&str] = &[
    "Positional",
    "Associative",
    "Callable",
    "Iterable",
    "Iterator",
    "PredictiveIterator",
    "Numeric",
    "Real",
    "Rational",
    "Stringy",
    "Mixy",
    "Setty",
    "Baggy",
    "QuantHash",
    "Blob",
    "Buf",
    "Dateish",
    "Scheduler",
    "Sequence",
    "PositionalBindFailover",
    "Systemic",
    "Awaitable",
    // Supplied as a real role with state by `ENUMERATION_ROLE_PRELUDE`, so
    // most consumers see it through `has_role`. It is listed here too because
    // one consumer runs BEFORE any prelude is registered: the compiler
    // qualifies a class header's `does` parent with the enclosing package
    // unless the name is a known core type, so without this entry
    // `unit module M; class C does Enumeration` compiled a parent named
    // `M::Enumeration` that nothing could ever resolve.
    "Enumeration",
    "NumericEnumeration",
    "StringyEnumeration",
    "NumericStringyEnumeration",
];

/// Is `name` one of [`BUILTIN_ROLE_NAMES`]?
pub fn is_builtin_role_name(name: &str) -> bool {
    BUILTIN_ROLE_NAMES.contains(&name)
}

/// Built-in types a user class may name as an `is`/`does` parent.
pub const BUILTIN_PARENT_TYPES: &[&str] = &[
    "Mu",
    "Any",
    "Cool",
    "Int",
    "Num",
    "Str",
    "Bool",
    "Rat",
    "FatRat",
    "Complex",
    "Array",
    "Hash",
    "List",
    "Map",
    "Set",
    "Bag",
    "Mix",
    "SetHash",
    "BagHash",
    "MixHash",
    "Range",
    "Pair",
    "IO",
    "IO::Path",
    "IO::Path::Unix",
    "IO::Path::Win32",
    "IO::Path::Cygwin",
    "IO::Path::QNX",
    "IO::Handle",
    "IO::Spec",
    "IO::Spec::Unix",
    "IO::Spec::Win32",
    "IO::Spec::Cygwin",
    "IO::Spec::QNX",
    "Regex",
    "Match",
    "Junction",
    "Exception",
    "Failure",
    "Version",
    "Nil",
    "Block",
    "Code",
    "Routine",
    "Sub",
    "Method",
    "Seq",
    "Slip",
    "Whatever",
    "WhateverCode",
    "HyperWhatever",
    "Callable",
    "Numeric",
    "Real",
    "Stringy",
    "Positional",
    "Associative",
    "Order",
    "Endian",
    "Proc",
    "Proc::Async",
    "Supply",
    "Supplier",
    // Scheduler is a composable built-in role in Raku (ParametricRoleGroupHOW);
    // a class may `does Scheduler` and supply its own `cue` (e.g. the
    // Test::Scheduler dist: `class Test::Scheduler does Scheduler {...}`).
    "Scheduler",
    "Setty",
    "Baggy",
    "Mixy",
    "Date",
    "DateTime",
    // Dateish is a real composable role in Raku (both Date and DateTime
    // themselves `does Dateish`); a user class may `does Dateish` and supply
    // its own state/private `!formatter`, e.g. TOML::Thumb's `Time::Local`.
    "Dateish",
    "Capture",
    "Grammar",
    "Parameter",
    "Proxy",
    "Signature",
    "Stash",
    "PseudoStash",
    "Metamodel::ClassHOW",
    "Metamodel::GrammarHOW",
    "Metamodel::ParametricRoleHOW",
];

/// NQP unboxes a numeric literal at its call site before a string op sees it.
/// A runtime numeric object still fails native string unboxing.
// Cost: O(n), n = digits in the literal's string form.
pub fn nqp_string_literal(val: &Value) -> Option<Value> {
    matches!(
        val.view(),
        ValueView::Int(_) | ValueView::Num(_) | ValueView::Rat(..)
    )
    .then(|| Value::str(val.to_string_value()))
}

/// `body` with `self` bound to the invocant the declaration names
/// (`my method m($s: $x)`), for a method whose value is called as a function:
/// its first argument binds `$s` only. `None` when no invocant is named.
// Cost: O(b) to copy the body, b = its statements; O(1) without a name.
pub fn body_with_self(
    param_defs: &[ParamDef],
    body: &[crate::ast::Stmt],
) -> Option<Vec<crate::ast::Stmt>> {
    let invocant = param_defs.first().filter(|pd| pd.is_invocant)?;
    if invocant.name.is_empty() || invocant.name == "self" {
        return None;
    }
    let source = if invocant.sigilless {
        crate::ast::Expr::BareWord(invocant.name.clone())
    } else {
        crate::ast::Expr::Var(invocant.name.clone())
    };
    let mut with_self = vec![crate::rakuast::pointy_bind::simple_pointy_bind(
        "self", &source, true,
    )];
    with_self.extend_from_slice(body);
    Some(with_self)
}

/// Compute the function-form parameter lists for an `our method` / `my
/// method` registered as a package-scoped / lexically-scoped function: with
/// an explicit invocant (`$self:` or `Int:D:`) the signature is kept;
/// otherwise a `self` parameter is prepended so the first argument gets
/// bound as `self` when calling this as a function.
pub fn method_sub_form_params(
    effective_params: &[String],
    effective_param_defs: &[ParamDef],
) -> (Vec<String>, Vec<ParamDef>) {
    let has_explicit_invocant = effective_param_defs.iter().any(|p| p.is_invocant);
    if has_explicit_invocant {
        (effective_params.to_vec(), effective_param_defs.to_vec())
    } else {
        // Prepend "self" as first param so the first argument
        // gets bound as `self` when calling this as a function.
        let mut sub_params = vec!["self".to_string()];
        sub_params.extend(
            effective_params
                .iter()
                .filter(|p| p.as_str() != "self")
                .cloned(),
        );
        let self_param = crate::ast::ParamDef {
            spans: Default::default(),
            trait_host: Default::default(),
            implicit_invocant: true,
            does_target: Default::default(),
            elems_exposed: Default::default(),
            elems_slipped: Default::default(),
            target: Default::default(),
            type_capture: None,
            type_capture_smiley: None,
            name: "self".to_string(),
            default: None,
            multi_invocant: true,
            required: false,
            named: false,
            named_alias: false,
            slurpy: false,
            double_slurpy: false,
            onearg: false,
            sigilless: false,
            type_constraint: None,
            literal_value: None,
            sub_signature: None,
            where_constraint: None,
            traits: Vec::new(),
            optional_marker: false,
            outer_sub_signature: None,
            code_signature: None,
            is_invocant: false,
            shape_constraints: None,
            block_param: false,
            code: Default::default(),
            trait_args: Vec::new(),
        };
        let mut sub_param_defs = vec![self_param];
        sub_param_defs.extend(
            effective_param_defs
                .iter()
                .filter(|p| !p.is_invocant)
                .cloned(),
        );
        (sub_params, sub_param_defs)
    }
}

/// Check if a name is a known pseudo-package (MY, OUTER, CORE, etc.)
pub fn is_pseudo_package_name(name: &str) -> bool {
    matches!(
        name,
        "SETTING"
            | "CALLER"
            | "CALLERS"
            | "OUTER"
            | "OUTERS"
            | "CORE"
            | "GLOBAL"
            | "MY"
            | "OUR"
            | "DYNAMIC"
            | "UNIT"
            | "LEXICAL"
            | "CLIENT"
    )
}

pub fn is_builtin_type(name: &str) -> bool {
    matches!(
        name,
        "Hash"
            | "Array"
            | "Int"
            | "Num"
            | "Rat"
            | "FatRat"
            | "Complex"
            | "Str"
            | "Bool"
            | "Pair"
            | "Map"
            | "QuantHash"
            | "Set"
            | "Bag"
            | "Mix"
            | "List"
            | "Seq"
            | "HyperSeq"
            | "RaceSeq"
            | "Range"
            | "Any"
            | "Mu"
            | "Cool"
            | "Real"
            | "Numeric"
            | "Rational"
            | "Stringy"
            | "Positional"
            | "Associative"
            | "Enumeration"
            | "Failure"
            | "Exception"
            | "Order"
            | "Unicode"
            | "Uni"
            | "NFC"
            | "NFD"
            | "NFKC"
            | "NFKD"
            | "Version"
            | "Nil"
            | "Regex"
            | "Block"
            | "Routine"
            | "Sub"
            | "Callable"
            | "Method"
            | "IO"
            | "Proc"
            | "Slip"
            | "Duration"
            | "Date"
            | "DateTime"
            | "Dateish"
            | "ObjAt"
            | "ValueObjAt"
            | "Code"
            | "Capture"
            | "Junction"
            | "Match"
            | "NQPMatchRole"
            | "Signature"
            | "Parameter"
            | "WhateverCode"
            | "HyperWhatever"
            | "Stash"
            | "PseudoStash"
            | "StrDistance"
            | "Scalar"
            | "SetHash"
            | "BagHash"
            | "MixHash"
            | "Setty"
            | "Baggy"
            | "Mixy"
            | "Grammar"
            | "Submethod"
            | "Label"
            | "Lock"
            | "Semaphore"
            | "Whatever"
            | "Format"
            | "Formatter"
            | "Formatter::Syntax"
            | "Instant"
            | "Buf"
            | "Blob"
            | "blob8"
            | "buf8"
            | "blob16"
            | "buf16"
            | "blob32"
            | "buf32"
            | "blob64"
            | "buf64"
            | "Endian"
            | "Kernel"
            | "CX::Warn"
            | "CX::Return"
            | "X::AdHoc"
            | "CompUnit"
            | "CompUnit::Handle"
            | "CompUnit::DependencySpecification"
            | "CompUnit::Repository"
            | "CompUnit::Repository::FileSystem"
            | "CompUnit::Repository::Installation"
            | "CompUnit::RepositoryRegistry"
            | "Distribution"
            | "Distribution::Hash"
            | "CompUnit::Repository::Distribution"
            | "CompUnit::Repository::Installation::LazyDistribution"
            | "Distribution::Path"
            | "Proxy"
            | "CallFrame"
            | "Backtrace"
            | "array"
            | "UInt"
            | "NativeInt"
            | "int8"
            | "int16"
            | "int32"
            | "int64"
            | "uint8"
            | "uint16"
            | "uint32"
            | "uint64"
            | "byte"
            | "int"
            | "uint"
            | "atomicint"
            // The C-width aliases from `NativeCall::Types` (see
            // `runtime::native_types::NATIVE_INT_TYPES`): naming one as a
            // term has to yield the type object, or `nativesizeof(ulong)`
            // sees a bare string.
            | "long"
            | "ulong"
            | "longlong"
            | "ulonglong"
            | "size_t"
            | "ssize_t"
            | "bool"
            | "num"
            | "num32"
            | "num64"
            | "str"
            | "IntStr"
            | "NumStr"
            | "RatStr"
            | "ComplexStr"
            | "Allomorph"
            | "Attribute"
            | "Collation"
            | "Cursor"
            | "Deprecation"
            | "X"
            | "Channel"
            | "Supply"
            | "Supplier"
            | "Promise"
            // The `PROCESS` pseudo-package names its own stash.
            | "PROCESS"
    )
    // Every row of the builtin type catalog is a core type too, so a type
    // added there resolves to its type object without a second list here
    // (`Macro` used to fall through to the name as a `Str`).
        || crate::builtin_types::catalog::builtin_type_info(name).is_some()
    // Every core ROLE is a core type name too. Consulting the single
    // core-role oracle instead of re-listing them here is what makes
    // `Sequence` / `PositionalBindFailover` (which have no registry entry of
    // any kind) resolve to their type objects as barewords.
        || is_builtin_role_name(name)
        || {
            // Handle parameterized types like Buf[uint8], Array[Int], etc.
            if let Some(open) = name.find('[')
                && name.ends_with(']')
                && open > 0
            {
                is_builtin_type(&name[..open])
            } else {
                false
            }
        }
}

/// Format the variable name for error messages, adding `$` sigil for
/// scalar variables that don't already have a sigil prefix.
/// Prefix of the compiler temp an lvalue subscript chain rooted at a method call
/// is bound to (`compile_expr_index_assign`). The rest of the name is the
/// accessor spelling plus a `#<n>` uniquifier, so an element type check raised
/// against the temp can still report `@!a` instead of an internal name.
pub const LVALUE_ROOT_TEMP_PREFIX: &str = "__mutsu_lvroot_";

/// Whether `name` (an internal `*`-prefixed dynamic var name, e.g. `*TOLERANCE`,
/// or an array/hash form that keeps its sigil, e.g. `%*OPTS`) is a built-in
/// dynamic variable provided by the runtime. Built-in dynamics are always
/// "declared" by the setting, so reading or assigning one before any user
/// `my $*X` must never be treated as a genuinely undeclared dynamic var --
/// shared by the compiler's X::Dynamic::Postdeclaration check
/// (`Compiler::check_dynamic_var_decl_errors`) and the VM's read-side
/// X::Dynamic::NotFound fallback (`OpCode::GetGlobal`'s final miss branch),
/// so the one whitelist cannot drift between the two.
pub fn is_builtin_dynamic_var(name: &str) -> bool {
    let bare = name.trim_start_matches(['$', '@', '%', '&']);
    let Some(bare) = bare.strip_prefix('*') else {
        return false;
    };
    matches!(
        bare,
        "OUT"
            | "ERR"
            | "IN"
            | "ARGFILES"
            | "ARGS"
            | "SPEC"
            | "CWD"
            | "TMPDIR"
            | "HOME"
            | "EXECUTABLE"
            | "EXECUTABLE-NAME"
            | "PROGRAM"
            | "PROGRAM-NAME"
            | "DISTRO"
            | "PERL"
            | "RAKU"
            | "VM"
            | "KERNEL"
            | "PID"
            | "TOLERANCE"
            | "COLLATION"
            | "DEFAULT-READ-ELEMS"
            | "INIT-INSTANT"
            | "REPO"
            | "RAT-OVERFLOW"
            | "SCHEDULER"
            | "THREAD"
            | "SAMPLER"
            | "USER"
            | "GROUP"
            | "LANG"
    )
}

/// `nqp::const::UNAME_*`: the indices of `nqp::uname`'s result.
pub fn uname_const_value(name: &str) -> Option<i64> {
    Some(match name {
        "UNAME_SYSNAME" => 0,
        "UNAME_RELEASE" => 1,
        "UNAME_VERSION" => 2,
        "UNAME_MACHINE" => 3,
        _ => return None,
    })
}

/// Whether a method of this name binds its invocant `is rw` to replace the
/// value it holds (`Str.subst-mutate`, `Str.substr-rw`): a receiver that is a subscript or an
/// `is rw` accessor is then compiled as the element's or attribute's location,
/// so the row can store the new value through it (ADR-13823's producers).
// Cost: O(1), one name compare.
pub fn writes_receiver_value(name: &str) -> bool {
    matches!(name, "subst-mutate" | "substr-rw")
}

/// Whether a method of this name appends elements to its receiver at either
/// end (`push`, `append`, `unshift`, `prepend`): its arguments are stored as
/// elements (so a native receiver wraps them to its element width first), an
/// undefined receiver vivifies into an `Array`, and a receiver held by an
/// instance's storage answers the updated instance. The VM's call-method ops
/// ask this instead of naming the four methods (ADR-21132 D6).
// Cost: O(1), a short name compare.
pub fn appends_elements(name: &str) -> bool {
    matches!(name, "push" | "append" | "unshift" | "prepend")
}

/// Whether an undefined receiver of a method of this name vivifies as a
/// `Hash` (the key stores, `ASSIGN-KEY` / `BIND-KEY`) rather than as an
/// `Array` (the push family).
// Cost: O(1), a short name compare.
pub fn vivifies_as_hash(name: &str) -> bool {
    matches!(name, "ASSIGN-KEY" | "BIND-KEY")
}

/// Whether a method of this name autovivifies an undefined receiver (the rows
/// above): the subscript receiver producer hands such a call the element's
/// location even when the element does not exist yet (ADR-13823).
// Cost: O(1), a short name compare.
pub fn vivifies_undefined_receiver(name: &str) -> bool {
    appends_elements(name) || vivifies_as_hash(name) || name == "ASSIGN-POS"
}

/// Whether a method of this name may write its receiver's *binding*: one of
/// `Any`'s rows above, which on an undefined receiver vivifies the binding
/// (or refuses a read-only one with the assignment's error). A receiver whose
/// binding is a `for` parameter's slot only (#19625) takes such a call through
/// the by-name binding instead (`for_topic_alias::param_alias_unobservable`).
// Cost: O(1), a short name compare.
pub fn writes_undefined_receiver_binding(name: &str) -> bool {
    vivifies_undefined_receiver(name)
}

pub fn term_symbol_from_name(name: &str) -> Option<&str> {
    // A sigilless `my \term:<x>` is stored under its term key (ADR-12441).
    let name = crate::term_names::term_spelling(name).unwrap_or(name);
    let bytes = name.as_bytes();
    if bytes.is_empty() {
        return None;
    }
    let starts_like_term = if bytes[0] == b't' {
        name.starts_with("term:<")
    } else if bytes[0] == b'&' {
        name.starts_with("&term:<")
    } else {
        false
    };
    if !starts_like_term {
        return None;
    }
    name.strip_prefix("term:<")
        .or_else(|| name.strip_prefix("&term:<"))
        .and_then(|s| s.strip_suffix('>'))
}

/// The export tag a package name denotes when it names a module's export
/// stash: `EXPORT::DEFAULT` -> `DEFAULT`, `Foo::EXPORT::ALL` -> `ALL`.
/// Any other package (including a deeper `EXPORT::A::B`) is not one.
///
/// `pub(crate)`: also consulted by `vm_register_sub_ops.rs`, which is a
/// different module tree, to implicitly export an `our sub`/`our multi
/// sub` declared directly inside such a package (see
/// `exec_register_sub_op`'s `SubScope::Our` branch).
pub fn export_stash_tag(package: &str) -> Option<&str> {
    let tag = match package.strip_prefix("EXPORT::") {
        Some(tag) => tag,
        None => package.split_once("::EXPORT::")?.1,
    };
    (!tag.is_empty() && !crate::qualified::is_qualified_str(tag)).then_some(tag)
}

/// The `nqp::const::CONTROL_*` bits (rakudo `src/core.c/Exception.rakumod`).
pub const CONTROL_ANY: i64 = 2;
pub const CONTROL_NEXT: i64 = 4;
pub const CONTROL_REDO: i64 = 8;
pub const CONTROL_LAST: i64 = 16;
pub const CONTROL_RETURN: i64 = 32;
pub const CONTROL_TAKE: i64 = 128;
pub const CONTROL_WARN: i64 = 256;
pub const CONTROL_SUCCEED: i64 = 512;
pub const CONTROL_PROCEED: i64 = 1024;
pub const CONTROL_LABELED: i64 = 4096;
pub const CONTROL_EMIT: i64 = 16384;
pub const CONTROL_DONE: i64 = 32768;

/// The `nqp::const::CONTROL_*` constants, by name, for the compiler's
/// constant folding (`nqp_const_value`).
pub fn control_const_value(name: &str) -> Option<i64> {
    Some(match name {
        "CONTROL_ANY" => CONTROL_ANY,
        "CONTROL_NEXT" => CONTROL_NEXT,
        "CONTROL_REDO" => CONTROL_REDO,
        "CONTROL_LAST" => CONTROL_LAST,
        "CONTROL_RETURN" => CONTROL_RETURN,
        "CONTROL_TAKE" => CONTROL_TAKE,
        "CONTROL_WARN" => CONTROL_WARN,
        "CONTROL_SUCCEED" => CONTROL_SUCCEED,
        "CONTROL_PROCEED" => CONTROL_PROCEED,
        "CONTROL_LABELED" => CONTROL_LABELED,
        "CONTROL_AWAIT" => 8192,
        "CONTROL_EMIT" => CONTROL_EMIT,
        "CONTROL_DONE" => CONTROL_DONE,
        _ => return None,
    })
}

/// Recursively collect variable names from sub_signature parameters.
// Cost: O(n), n = parameters in the nested signatures.
pub fn collect_sub_signature_names(
    sub_sig: &Option<Vec<ParamDef>>,
    names: &mut std::collections::HashSet<String>,
) {
    if let Some(params) = sub_sig {
        for sp in params {
            if !sp.name.is_empty() {
                names.insert(sp.storage_name().into_owned());
            }
            collect_sub_signature_names(&sp.sub_signature, names);
        }
    }
}

/// Whether `name` spells a core enum value with its enum's name
/// (`Bool::True`, `Order::Less`, `Endian::LittleEndian`): a definite return
/// spec of that value, as its bare spelling is (#18010). The enums are `Bool`
/// and [`crate::builtin_enum_consts::ENUMS`].
// Cost: O(e + v), e = the core enums, v = the named enum's variants.
pub fn is_qualified_builtin_enum_value(name: &str) -> bool {
    let Some((enum_name, value)) =
        crate::qualified::split_qualified(crate::symbol::Symbol::intern(name))
    else {
        return false;
    };
    let (enum_name, value) = (enum_name.resolve(), value.resolve());
    if enum_name == "Bool" {
        return value == "True" || value == "False";
    }
    crate::builtin_enum_consts::ENUMS
        .iter()
        .find(|e| e.name == enum_name)
        .is_some_and(|e| e.variant_index(&value).is_some())
}
