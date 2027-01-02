use super::*;
use crate::ast::Stmt;

/// Source for builtin parametric roles that are not yet representable as native
/// `RoleDef`s. These are parsed once and prepended to programs that reference
/// them, so they register through the ordinary RoleDecl path.
///
/// Every prelude declaration is written `GLOBAL::Name` on purpose: a prelude is
/// spliced into the compunit that references it, and for a `unit module M` file
/// the runtime package switch is emitted at the top of the unit — so a bare
/// `role Rational` would register as `M::Rational`, a *different* type from the
/// builtin (`Pointer[T]` then failed with "M::Pointer cannot be parameterized").
/// The `GLOBAL::` prefix is stripped by class/role registration, pinning these
/// to the global namespace whatever package the host file declares.
pub(super) const RATIONAL_ROLE_PRELUDE: &str = r#"
role GLOBAL::Rational[::NuT = Int, ::DeT = Int] does Real {
    has NuT $.numerator = 0;
    has DeT $.denominator = 1;
    method new(NuT \nu = 0, DeT \de = 1) is hidden-from-backtrace {
        my $gcd = (nu gcd de) || 1;
        my $n = nu div $gcd;
        my $d = de div $gcd;
        if $d < 0 { $n = -$n; $d = -$d; }
        # NuT/DeT is usually a genuine class (Int, or a user Int-subclass), and
        # constructing THAT type's own instance from the reduced Int is what
        # keeps `does Rational[Foo, Foo]` (Foo a user `class Foo is Int {}`)
        # storing a real `Foo`, not a bare Int. But a *subset* (built-in `UInt`,
        # or a user `subset ... of ...`) can never be `.new()`-ed at all --
        # "Cannot instantiate a subtype" -- so for those the value coming out
        # of the gcd reduction, already checked against `NuT`/`DeT` by the
        # parameter binding above, is used as-is (#9795).
        my $numerator   = (NuT.HOW ~~ Metamodel::SubsetHOW) ?? $n !! NuT.new($n);
        my $denominator = (DeT.HOW ~~ Metamodel::SubsetHOW) ?? $d !! DeT.new($d);
        self.bless(:$numerator, :$denominator);
    }
    method nude { self.numerator, self.denominator }
    multi method Bool(Rational:U:) { False }
    multi method Bool(Rational:D:) { self.numerator != 0 }
    # The numeric surface every Rakudo `Rational` carries. Without it a punned
    # `Rational[Int,Int]` had a numerator and a denominator but no way to say
    # what number it *is*: `.Str` fell through to the type-object rendering
    # ("Rational[Int,Int]()"), which is what made JSON::Fast emit that in place
    # of `0.3` for a `Rational[Int,Int]` value. Everything derives from the one
    # division, so `.Int` truncates (Rat semantics) rather than flooring the way
    # a bare `div` on the two attributes would.
    method Rat(Real:D:) { self.numerator / self.denominator }
    method Numeric { self.Rat }
    method Num(Rational:D:) { self.Rat.Num }
    method Bridge { self.Rat.Num }
    method Int { self.Rat.Int }
    method Str { self.Rat.Str }
    method abs { self.Rat.abs }
    method floor { self.Rat.floor }
    method ceiling { self.Rat.ceiling }
}
"#;

/// Builtin `IO::Socket` role. Raku's socket classes (`IO::Socket::INET`,
/// `IO::Socket::Async`) are native in mutsu, but the base `IO::Socket` role is
/// only needed so a *user* class can compose it — the community
/// `IO::Socket::SSL` binding is written `class IO::Socket::SSL does IO::Socket`
/// and overrides the socket methods itself. A minimal role (carrying just the
/// newline-separator accessors the SSL class reads) is enough to make the
/// composition succeed; parsed once and prepended like the other preludes.
pub(super) const IO_SOCKET_ROLE_PRELUDE: &str = r#"
role GLOBAL::IO::Socket {
    has $.nl-in is rw = "\n";
    has $.nl-out is rw = "\n";
}
"#;

/// Builtin `CompUnit::Repository::Spec`: the parsed form of a `inst#/path` /
/// `file#/path` repository specification. Rakudo's attributes are
/// `$!short-id $!Str $!path %!options`. `from-string` splits on `#` as
/// Rakudo's does (measured against `raku`, not copied): a spec without `#` is
/// the path under the default short-id; otherwise the first segment is the
/// short-id, the last non-empty one the path, and a middle `name<value>`
/// segment an option.
pub(super) const COMPUNIT_REPOSITORY_SPEC_PRELUDE: &str = r#"
class GLOBAL::CompUnit::Repository::Spec {
    has Str $.short-id;
    has Str $.Str;
    has $.path;
    has %.options;

    method from-string(::?CLASS:U: Str:D $spec, Str:D $default-short-id) {
        my @segment = $spec.split('#');
        my ($short-id, $path);
        my $text = $spec;
        my %options;
        if @segment == 1 {
            $short-id = $default-short-id;
            $path = $spec;
            $text = "$short-id#$spec";
        }
        else {
            $short-id = @segment.shift;
            @segment.pop while @segment > 1 && @segment[*-1] eq '';
            $path = @segment.pop;
            for @segment {
                %options{$0.Str} = $1.Str if $_ ~~ /^ (\w+) '<' (.*) '>' $/;
            }
        }
        self.new(:$short-id, :Str($text), :$path, :%options)
    }
}
"#;

/// Builtin `Distribution::Locally`: a `Distribution` that lives under a
/// directory (`prefix`). Rakudo's `Distribution::Path` composes it, and
/// ecosystem code mixes it into its own distribution classes
/// (`self does Distribution::Locally(:$prefix)`). Its one method hands back an
/// UNOPENED `IO::Handle` on the file the `files` map (or, failing that, the
/// address itself) names under the prefix -- measured against `raku`.
pub(super) const DISTRIBUTION_LOCALLY_PRELUDE: &str = r#"
role GLOBAL::Distribution::Locally does Distribution {
    has IO::Path $.prefix;

    method content($address) {
        my $file = (self.meta<files> // {}){$address} // $address;
        IO::Handle.new(:path(IO::Path.new(~$file, :CWD($!prefix.absolute))))
    }
}
"#;

/// Builtin `Enumeration` role. mutsu models the role's behaviour natively for
/// *enum values* (they are their own `Value` shape, with native `key`/`value`/
/// `kv`/`pair`/`Numeric` methods), but Rakudo's `Enumeration` is a real role
/// with state — `has $.key`, `has $.value` — that an ordinary user class may
/// compose to get a key/value pair with the enum API on top, and the
/// documentation's own example does exactly that (`class DNA does Enumeration`
/// in `raku-doc/doc/Type/Enumeration.rakudoc`; `Logic::Ternary` in the
/// ecosystem). Supplying it as a real role rather than as a second native
/// implementation is what makes a composing class get the state, the generated
/// accessors, and the attribute-collision diagnostics for free.
///
/// The method set is exactly the part of `Enumeration.^methods` that WORKS on a
/// composing class in Rakudo, measured there rather than copied from the role's
/// source: `enums`, `pred`, `succ`, `pick`, `roll` and `CALL-ME` all reach
/// `self.^enum_values`, which a `ClassHOW` does not have, so in Rakudo they die
/// ("No such method 'enum_values' for invocant of type
/// 'Metamodel::ClassHOW'") and faking them here would be a divergence,
/// not a feature. `.Str` is likewise absent deliberately: Rakudo's composing
/// class falls back to `Mu.Str` (`Tern<4665716083224>`), even though a real
/// enum value stringifies to its key.
pub(super) const ENUMERATION_ROLE_PRELUDE: &str = r#"
role GLOBAL::Enumeration {
    has $.key;
    has $.value;
    # Every one of these is a `multi` with an explicit `::?CLASS:D:` invocant
    # because that is what rakudo has: measured on `class C does Enumeration {}`,
    # they arrive as candidates on `Mu`'s and `Any`'s own dispatchers
    # (`C.^methods` reports `gist multi=True pkg=Mu`, `kv multi=True pkg=Any`,
    # and likewise `raku`/`Numeric`/`Int`/`Real`), not as `only` methods of the
    # role. The difference is load-bearing, not cosmetic: rakudo rejects
    # `multi method gist` in a class whose role supplied an `only` `gist`
    # ("Cannot have a multi candidate for 'gist' when an only method is also in
    # the package"), so declaring these `only` would make the documented
    # `class DNA does Enumeration { multi method gist(::?CLASS:D:) {...} }`
    # override unwritable -- under mutsu it surfaced as `Ambiguous call to
    # 'gist(DNA: )'` once a class multi with a matching invocant smiley stopped
    # displacing the role's candidate (#8119).
    multi method kv(::?CLASS:D:) { self.key, self.value }
    multi method pair(::?CLASS:D:) { self.key => self.value }
    multi method Numeric(::?CLASS:D:) { self.value }
    multi method Int(::?CLASS:D:) { self.value.Int }
    multi method Real(::?CLASS:D:) { self.value }
    multi method gist(::?CLASS:D:) { self.key.Str }
    multi method raku(::?CLASS:D:) { self.^name ~ '::' ~ self.key }
}
# The marker roles rakudo's EnumHOW mixes into a numeric / stringy enum. A
# declared enum's values type-check against them natively
# (`enum_marker_role`); these declarations give the names a real role type
# object for the MOP (`Metamodel::EnumHOW.new_type(...).^add_role(...)`) and
# for classes that compose them.
role GLOBAL::NumericEnumeration {
    multi method Str(::?CLASS:D:) { self.key }
}
role GLOBAL::StringyEnumeration {
    multi method Str(::?CLASS:D:) { self.value }
}
role GLOBAL::NumericStringyEnumeration {
    multi method Str(::?CLASS:D:) { self.key }
}
"#;

/// `trait_mod:<does>` — CORE.setting's callable form of the `does` mixin
/// operator, with the same three overloads Rakudo's `SETTING::src/core.c/
/// traits.rakumod` declares (verified against real `raku`: calling it with a
/// user-declared colliding candidate raises `X::Multi::Ambiguous` there, which
/// is only possible if the builtin genuinely exists as a multi candidate). It
/// is not a Raku builtin listed in `Language/perl-func.rakudoc` (trait_mod
/// subs never are — see `trait_mod:<is>`'s own absence from that list), but it
/// IS a real always-present CORE.setting sub, unlike the NativeCall preludes
/// above which are opt-in module surface. It has to be injected the same way
/// (real Raku source, registered through the ordinary multi-sub path) rather
/// than as native Rust dispatch logic, specifically so that a user's own
/// colliding `multi sub trait_mod:<does>` candidate is compared against this
/// one by the SAME `choose_best_matching_candidate` narrowness/ambiguity
/// engine real multi-dispatch uses — a native fallback tier is tried only
/// when no compiled candidate matches at all, so it can never collide.
///
/// Each candidate delegates to the `__mutsu_trait_mod_does_apply` primitive
/// (`vm::vm_trait_mod_does_ops`), which performs the actual mixin via the same
/// `vm_does_values` the `does` operator uses, and — for the `Variable:D`
/// overload — resolves the reflected variable's live value by name and
/// writes the mixed result back into it (see `does the mixin propagate back`
/// in `vm_var_trait_ops::exec_apply_var_trait_op`, which arms the existing
/// `TraitWritebackCapture` `key`/`value` relay the same way the Routine-`is`-trait
/// case already does).
///
/// The first (class-level) overload is written `Mu $doee, Mu $role` rather
/// than Rakudo's `Mu:U $doee, Mu:U $role`: mutsu's multi-dispatch narrowness
/// ranking (`dispatch_candidates::candidate_specificity_rank_for_args`)
/// treats ANY smiley'd constraint as "meaningfully typed" even when the base
/// type is the universal `Mu`/`Any` — unlike Rakudo, which ranks a bare `Mu`
/// and a `Mu:U` as equally unconstrained for narrowness purposes. Keeping the
/// smiley here would make this candidate strictly outrank an untyped
/// user-declared `(Mu \v, Mu \r)` candidate of the same arity instead of
/// tying with it, silently swallowing the ambiguity real Raku reports (see
/// the repro in `t/trait-mod-does-callable.t`). The cost is that this
/// fallback overload now also accepts a *defined* first argument that isn't
/// `Variable:D`/`Attribute:D`-shaped (Rakudo's `:U` would reject that with a
/// "no candidate" error instead) — an acceptable, documented narrowing of
/// fidelity given nothing in scope calls this overload with such an
/// argument; `apply_trait_mod_does` just performs a plain value mixin for it.
pub(super) const TRAIT_MOD_DOES_PRELUDE: &str = r#"
multi sub trait_mod:<does>(Variable:D $v, Mu:U $role) is export {
    __mutsu_trait_mod_does_apply($v, $role);
}
multi sub trait_mod:<does>(Attribute:D $a, Mu:U $role) is export {
    __mutsu_trait_mod_does_apply($a, $role);
}
multi sub trait_mod:<does>(Mu $doee, Mu $role) is export {
    __mutsu_trait_mod_does_apply($doee, $role);
}
"#;

/// `trait_mod:<of>` / `trait_mod:<returns>(Routine:D, Mu:U)` — CORE.setting's
/// candidates behind a declaration's `of T` / `returns T`, made callable
/// directly so a distribution's own routine-trait handler can re-dispatch to
/// them (`Path::Finder`'s `is constraint` does `trait_mod:<of>($method, ...)`).
/// `__mutsu_routine_set_returns` records the type (`vm::vm_trait_mod_of_ops`).
pub(super) const TRAIT_MOD_OF_PRELUDE: &str = r#"
multi sub trait_mod:<of>(Routine:D \r, Mu:U \type) is export {
    __mutsu_routine_set_returns(r, type);
}
multi sub trait_mod:<returns>(Routine:D \r, Mu:U \type) is export {
    __mutsu_routine_set_returns(r, type);
}
"#;

/// `trait_mod:<is>(Attribute:D $attr, :$default!)` — CORE.setting's candidate
/// behind the literal `has $.x is default(...)` sugar, made callable directly
/// so a distribution's own attribute-trait handler can re-dispatch to it.
///
/// mutsu applies `is default(...)` written directly on a `has` line as
/// parse-time sugar (`CompiledAttrDecl::is_default`,
/// `registration_class_body_attr.rs`), which is invisible to a *runtime* call
/// against an already-built `Attribute` meta-object. `ASN::BER`'s
/// `ASN::Types` composes a custom `DefaultValue` role for its own `is
/// default-value(...)` trait and then reuses CORE's own default machinery on
/// the same attribute: `trait_mod:<is>($attr, :default($default-value))`. Real
/// Rakudo answers that call because `trait_mod:<is>` is one CORE.setting multi
/// with dozens of candidates; without this one mutsu has none for `:default`
/// at all, so the call falls through to "no candidate" and (since it runs
/// nested inside the OUTER `is default-value` dispatch) is reported as that
/// outer trait being unknown instead.
///
/// `__mutsu_attribute_set_default` records the value on the attribute
/// meta-object (`attribute_core_traits::record_core_default`); the
/// declaration site reads it back after the attribute's own custom traits ran
/// and folds it into the attribute's compiled default, exactly as if `is
/// default(...)` had been written on the `has` line itself.
pub(super) const TRAIT_MOD_IS_DEFAULT_PRELUDE: &str = r#"
multi sub trait_mod:<is>(Attribute:D $attr, :$default!) is export {
    __mutsu_attribute_set_default($attr, $default);
}
"#;

/// `Metamodel::Naming` and `Metamodel::Stashing` -- the two metaroles a custom
/// HOW composes to become a *named* metaobject.
///
/// `Type/Metamodel/Stashing.rakudoc:45` is the worked example, and it is a
/// `does` clause, not a `Metamodel::`-prefixed name a match happens to accept:
///
/// ```raku
/// class WithStashHOW does Metamodel::Naming does Metamodel::Stashing {
///     method new_type(WithStashHOW:_: Str:D :$name! --> Mu) {
///         my WithStashHOW:D $meta := self.new;
///         my Mu             $type := Metamodel::Primitives.create_type: $meta, 'Uninstantiable';
///         $meta.set_name: $type, $name;
///         self.add_stash: $type
///     }
/// }
/// ```
///
/// They are provided as real roles rather than as names the `does` validator is
/// taught to wave through, because a user HOW has to be able to `.^does` them,
/// call them on `self`, and override them.
///
/// **The name is state on the METAOBJECT, not on the type.** That is Rakudo's
/// shape (`role Metamodel::Naming { has $!name; method name($obj) { $!name } }`)
/// and it is load-bearing, not an implementation detail: `.^name` is
/// `$type.HOW.name($type)`, so a type minted by `create_type` reports the name
/// its own `$meta` was told, and a *different* instance of the same HOW class
/// reports nothing. Verified against `raku`: after the example above,
/// `WithStashHOW.new.name(WithStash)` answers the empty string, while
/// `WithStash.^name` answers `WithStash`. Storing the name against the type
/// instead would make those two agree and be wrong.
///
/// `add_stash` "creates and sets a stash for a type, returning `$type_obj`"
/// (`Type/Metamodel/Stashing.rakudoc`). mutsu's package stashes are created on
/// demand and keyed by the type's name, so asking for the type's `.WHO` is the
/// creation step; the method still has to answer `$type_obj`, since the
/// documented HOW ends `new_type` with it.
pub(super) const METAMODEL_ROLE_PRELUDE: &[(&str, &str)] = &[
    (
        "Naming",
        r#"
role GLOBAL::Metamodel::Naming {
    has $!name;
    has $!shortname;
    has $!locking;
    method name(Mu $obj) { $!name // '' }
    method set_name(Mu $obj, $new_name) { $!name = $new_name }
}
"#,
    ),
    (
        "Stashing",
        r#"
role GLOBAL::Metamodel::Stashing {
    method add_stash(Mu $type_obj) { $type_obj.WHO; $type_obj }
}
"#,
    ),
    // `DefaultParent`: the type a class gets as its parent when it names none.
    // Rakudo's methods take the type alone (no `$obj`), and an unset parent
    // answers `Mu` / `0` (measured on rakudo 2026.09).
    (
        "DefaultParent",
        r#"
role GLOBAL::Metamodel::DefaultParent {
    has Mu $!default_parent_type;
    has $!default_parent_set;
    method set_default_parent_type(Mu $type) { $!default_parent_set = 1; $!default_parent_type := $type }
    method get_default_parent_type() { $!default_parent_type }
    method has_default_parent_type() { $!default_parent_set ?? 1 !! 0 }
}
"#,
    ),
    // `Mixins`: the flag and attribute a mixin type records. `mixin` itself is
    // the native HOW's. Arities as rakudo's NQP methods answer them (measured:
    // `set_is_mixin` takes none, the readers take an optional `$obj`).
    (
        "Mixins",
        r#"
role GLOBAL::Metamodel::Mixins {
    has $!is_mixin;
    has $!mixin_attribute;
    has $!mixin_cache;
    method set_is_mixin() { $!is_mixin = 1 }
    method is_mixin(Mu $obj?) { $!is_mixin ?? 1 !! 0 }
    method set_mixin_attribute($attr) { $!mixin_attribute = $attr }
    method mixin_attribute(Mu $obj?) { $!mixin_attribute }
    method setup_mixin_cache(Mu $obj) { $!mixin_cache := {}; Nil }
    method flush_cache(Mu $obj?) { $!mixin_cache := {}; Nil }
    method generate_mixin(Mu $obj, @roles) { $obj.^mixin(|@roles) }
}
"#,
    ),
    // `MultipleInheritance`'s `hidden` flag (`add_parent`, `parents` and the rest
    // are the native HOW's). The roles below declare rakudo's private
    // attributes (measured: `class H does Metamodel::X {}; H.^attributes`), so
    // a metaclass built from the roles that reads or binds them directly
    // compiles (Inline::Perl5::ClassHOW binds `@!parents` and `@!hides`,
    // #21795). rakudo's NQP `@!hides` is null until bound, so `hides` of a
    // fresh HOW answers `Mu`.
    (
        "MultipleInheritance",
        r#"
role GLOBAL::Metamodel::MultipleInheritance {
    has @!parents;
    has @!hides;
    has %!hides_ids;
    has $!hidden;
    has @!excluded;
    method set_hidden(Mu $obj?) { $!hidden = 1 }
    method hidden(Mu $obj?) { $!hidden ?? 1 !! 0 }
    method hides(Mu $obj?) { @!hides ?? @!hides !! Mu }
    method hides_parent(Mu $obj, Mu $parent) {
        for @!hides -> $h { return 1 if $h === $parent }
        0
    }
    method exclude_parent(Mu $parent) { @!excluded.push($parent); Nil }
}
"#,
    ),
    // The containers and the method dispatch below are composed into the native
    // `Metamodel::ClassHOW` already: its `add_method`, `add_role`,
    // `add_attribute`, `find_method`, ... are the roles' methods. A custom HOW
    // that composes them again gets the role (`.^does`, the name in `does`)
    // and keeps the inherited behaviour, which re-declaring them here would
    // shadow.
    ("MROBasedMethodDispatch", "role GLOBAL::Metamodel::MROBasedMethodDispatch { }\n"),
    ("RoleContainer", "role GLOBAL::Metamodel::RoleContainer { }\n"),
    (
        "AttributeContainer",
        "role GLOBAL::Metamodel::AttributeContainer { has @!attributes; has %!attribute_lookup; has $!attr_rw_by_default; }\n",
    ),
    ("MethodContainer", "role GLOBAL::Metamodel::MethodContainer { }\n"),
    // The same for the MRO computation, the build plan, multi-method
    // incorporation and REPR composition: the native HOW does them. A
    // metaclass written from rakudo's roles names them all in its `does`
    // list (Inline::Perl5::ClassHOW, #21795).
    ("C3MRO", "role GLOBAL::Metamodel::C3MRO { has $!mro; }\n"),
    (
        "BUILDPLAN",
        "role GLOBAL::Metamodel::BUILDPLAN { has @!BUILDALLPLAN; has @!BUILDPLAN; }\n",
    ),
    (
        "MultiMethodContainer",
        "role GLOBAL::Metamodel::MultiMethodContainer { has @!multi_methods_to_incorporate; has %!multi_candidate_names; }\n",
    ),
    (
        "REPRComposeProtocol",
        "role GLOBAL::Metamodel::REPRComposeProtocol { has $!composed_repr; }\n",
    ),
];

/// Builtin `X::Wrapper` role (Rakudo core since ~2023.10; see
/// `AttrX::Mooish`'s own `AttrX::Mooish::X::Wrapper` bundled polyfill for
/// compilers older than that, whose attribute/method set this was measured
/// against with a live `raku` -- `X::Wrapper.^attributes` reports exactly
/// `$!exception $!ex-payload $!is-raku-exception`). It lets an exception
/// class wrap a lower-level (possibly non-Raku) exception it was constructed
/// from and expose a formatted "caused by" message for it.
///
/// mutsu composed the *name* `X::Wrapper` correctly already (it is a
/// registered core role, needed so `X::` colliding with a user-declared
/// sibling of the same short name resolves to this and not an empty stub —
/// see the roast-vs-ecosystem distinction in `is_builtin_role_name`), but
/// carried none of its actual state or methods, so any class composing it
/// via `.^add_role(::('X::Wrapper'))` and calling `self!wrappee-message`
/// died with `X::Method::NotFound` (#8573).
pub(super) const X_WRAPPER_ROLE_PRELUDE: &str = r#"
role GLOBAL::X::Wrapper {
    has Mu $!exception is required is built(:bind);
    has Mu $!ex-payload;
    has $!is-raku-exception;

    method exception is raw {
        my $ex := nqp::decont($!exception);
        nqp::isconcrete(nqp::decont($!ex-payload))
            ?? $!ex-payload
            !! ($!ex-payload := nqp::istype($ex, Exception) ?? $ex !! (nqp::ifnull(nqp::getpayload($ex), $ex)))
    }

    method !is-raku-exception {
        $!is-raku-exception //= nqp::istype(self.exception, Exception)
    }

    method !wrappee-message(:$concise, :$details) {
        my $ex-msg := self!is-raku-exception ?? $!ex-payload.message !! nqp::getmessage($!ex-payload);
        my $message :=
            $concise
                ?? $ex-msg
                !! ($!is-raku-exception
                    ?? $!ex-payload.gist
                    !! $ex-msg ~ "\n" ~ Backtrace.new(nqp::backtrace($!exception)));
        $details ?? "; exception details:\n\n" ~ $message.indent(4) !! $message
    }

    method !exception-name-message {
        self!is-raku-exception ?? " with " ~ $!ex-payload.^name !! ""
    }
}
"#;

/// What [`Interpreter::run_unit`] does with a program.
#[derive(Clone, Copy)]
enum UnitRun<'a> {
    Program,
    /// `-c`.
    CompileOnly,
    /// A REPL line, whose last statement is its value.
    ValueTail,
    /// `--doc=RENDERER`.
    Doc(&'a str),
}

impl Interpreter {
    /// The source-driven half of `$=pod`: the ordinary Pod blocks.
    ///
    /// `run()` needs this apart from the declarator half: the declarator
    /// entries want the parsed AST (so each one gets a concrete
    /// routine/attribute `WHEREFORE` rather than a bare type placeholder) and
    /// the documentation the parse attached. What is wrong with a Pod block
    /// is the parse's to report.
    pub(crate) fn collect_pod_sources(&mut self, source: &str) {
        self.collect_pod_blocks(source);
    }

    /// Populate `$=pod` and the declarator doc-comment table (what `.WHY`
    /// reads) for a compilation unit: its source's Pod blocks, and the
    /// declarator documentation `docs` its parse attached to the declarations
    /// in `stmts` (see `parser::decl_doc::take_unit_docs`).
    ///
    /// `run` does this before executing the mainline, and `--doc` mode must do
    /// the same before running `DOC INIT` blocks: those blocks exist precisely
    /// to render the document (`DOC INIT { use Pod::To::Text; pod2text($=pod) }`),
    /// so `$=pod` has to be established by the time they run.
    pub(crate) fn establish_pod_variables_from_stmts(
        &mut self,
        source: &str,
        stmts: &[Stmt],
        docs: Vec<DocComment>,
    ) {
        self.establish_pod_variables_from_stmts_in(source, None, stmts, docs);
    }

    /// [`Self::establish_pod_variables_from_stmts`], rebuilding the Pod
    /// blocks from just `pod_ranges` of `source` when a precompiled module
    /// recorded them (ADR-12026 §2.4).
    pub(crate) fn establish_pod_variables_from_stmts_in(
        &mut self,
        source: &str,
        pod_ranges: Option<&super::io_pod_blocks::PodRanges>,
        stmts: &[Stmt],
        docs: Vec<DocComment>,
    ) {
        match pod_ranges {
            Some(ranges) => self.collect_pod_blocks_in_ranges(source, ranges),
            None => self.collect_pod_sources(source),
        }
        self.add_pod_declarator_entries_from_stmts(stmts, docs);
    }

    /// Run `input` as a program: its final statement is in sink context, as
    /// in Raku (an unhandled `Failure` there throws, a user `sink` runs).
    pub fn run(&mut self, input: &str) -> Result<String, RuntimeError> {
        self.run_unit(input, UnitRun::Program)
    }

    /// `-c`: compile `input` and run only what happens at compile time -- the
    /// BEGIN prologue and the CHECK phasers -- leaving INIT, the mainline and
    /// END phasers unrun.
    pub fn run_compile_only(&mut self, input: &str) -> Result<String, RuntimeError> {
        self.run_unit(input, UnitRun::CompileOnly)
    }

    /// Run `input` as a REPL line: its final statement is the line's value
    /// (reported through `last_value`), not sunk — the rule `EVAL` follows.
    pub fn run_value_tail(&mut self, input: &str) -> Result<String, RuntimeError> {
        crate::parser::set_eval_value_tail();
        self.run_unit(input, UnitRun::ValueTail)
    }

    /// `--doc=RENDERER`: render the Pod of `input` in place of its mainline.
    /// Its compile-time and INIT phasers run, those marked `DOC` too.
    pub fn run_doc(&mut self, input: &str, renderer: &str) -> Result<String, RuntimeError> {
        self.run_unit(input, UnitRun::Doc(renderer))
    }

    /// The body of [`Self::run`] and the entry points beside it.
    fn run_unit(
        &mut self,
        input: &str,
        run: UnitRun<'_>,
    ) -> Result<String, RuntimeError> {
        // Whether the unit's final statement is sunk (`Compiler::unit_tail_sinks`).
        let sink_tail = !matches!(run, UnitRun::ValueTail);
        let compile_only = matches!(run, UnitRun::CompileOnly);
        // Fresh top-level program: forget which parse warnings were already
        // surfaced by a previous `run()` on this Interpreter (REPL lines,
        // `#[test]` helpers, ... — see `surfaced_parse_warnings`), so this
        // run's warnings are not silently swallowed by a stale entry from an
        // unrelated earlier program.
        self.io.surfaced_parse_warnings.clear();
        // `MUTSU_GC_COLLECT_NOW=1` (§9.2): one collect right at program start.
        crate::gc::startup_collect_if_requested();
        let preprocessed = crate::runtime::run_roast_preprocess::maybe_preprocess_roast_directives(input);
        if !self.env.contains_key("*PROGRAM") {
            self.env
                .insert("*PROGRAM".to_string(), Value::str(String::new()));
        }
        // ADR-0086: with `$*PROGRAM`/`@*ARGS` now seeded (`set_program_path` /
        // `set_args` run between `Interpreter::new()` and here), move the
        // built-in dynamics out of the env's own map and into the
        // per-interpreter base tier, so no closure this program creates rebuilds
        // the ~20 of them into its capture. Idempotent, so a REPL's second
        // `run()` is a no-op.
        self.hoist_builtin_dynamics();
        // Only the source-driven half of `$=pod` can be built here, for a
        // BEGIN that runs at parse time; the declarator half is appended once
        // the AST exists, just below.
        self.collect_pod_sources(&preprocessed);
        let file_name = self
            .io
            .program_path
            .clone()
            .unwrap_or_else(|| "<unknown>".to_string());
        // #8719: one source file, one runtime identity. The unit stamp every
        // chunk carries (`CompiledCode::source_file`) and the env's `?FILE` --
        // which is what a `RoutineFrame` call site, `Code.file`, `CallFrame.file`
        // and a backtrace report -- are the SAME string, the path as the program
        // was invoked with. This used to be the one compilation unit in mutsu
        // where they disagreed: the stamp went through `fs::canonicalize` while
        // the env kept the spelling, so a profile's line rows and callsite rows
        // named one file two ways and could not be joined. A `use`d module and
        // an `EVAL` already published one string to both.
        //
        // `$?FILE` keeps its own, absolutified spelling -- that split is
        // rakudo's own (measured: `$?FILE` is `$*CWD`-joined, `Code.file` is the
        // path as spelled), and `EVAL` already implements it. Absolutifying
        // rather than canonicalizing also matches rakudo exactly, which does not
        // resolve symlinks or fold `.`/`..`; it costs no syscall, and it keeps
        // the two spellings derivable from each other.
        let source_file = if crate::runtime::builtins_eval_misc::is_pseudo_unit_name(&file_name) {
            // `-e`, `<repl>`, `<unknown>`: not a path, so there is nothing to
            // resolve it against. rakudo reports `-e` for `$?FILE` too.
            file_name.clone()
        } else {
            self.absolutify_unit_name(&file_name)
        };
        let unit_file = crate::symbol::Symbol::intern(&file_name);
        self.env.insert("?FILE".to_string(), Value::str(file_name));
        // ADR-0106 Slice 0: publish this compilation unit's identity for every
        // chunk compiled from here on -- the BEGIN-time compiles below, the
        // mainline itself, and any on-the-fly compile the running program
        // triggers. A `use`d module and an `EVAL` re-publish their own over
        // this one for the span they own.
        let _unit_file = crate::unit_source_file::UnitSourceFileGuard::enter(Some(unit_file));
        let _unit_text = crate::unit_source_text::UnitSourceTextGuard::enter(&preprocessed);
        crate::unit_source_text::set_cli_uses(std::mem::take(&mut self.module.cli_use_count));
        self.cur_source_line = 1;
        self.set_parser_lib_paths_for_parse();
        crate::parser::set_parser_program_path(self.io.program_path.clone());
        crate::parser::set_parser_preload_modules(self.module.preload_modules.clone());
        // `$?FILE` folds to the file of the compilation unit being parsed (see
        // the parser's scalar-var twigil handling); for the mainline that is the
        // script itself.
        let saved_source_file = crate::parser::set_parser_source_file(Some(source_file));
        // The parse loads each `use`d module as it reaches it (ADR-17558).
        let unit_parse = crate::unit_source_text::UnitParseGuard::enter(
            self.module.preload_modules.is_empty(),
        );
        let parse_result =
            self.parse_program_with_loader(|| {
                crate::parse_dispatch::parse_compilation_unit_of(&preprocessed)
            });
        drop(unit_parse);
        let unit_docs = crate::parser::decl_doc::take_unit_docs();
        crate::parser::set_parser_source_file(saved_source_file);
        crate::parser::clear_parser_lib_paths();
        // The parse warnings (e.g. duplicate traits) go out once the unit has
        // compiled: an error found after the parse is reported with them.
        let unit_warnings = crate::parser::take_parse_warnings();
        // A `BEGIN` that ran at parse time called `exit` (ADR-17558 §7.16):
        // the parse stopped there, and the program ends as an `exit` in its
        // prologue would end it, running its END phasers.
        if parse_result.is_err() && self.control.halted {
            self.finish()?;
            return Ok(self.io.output_sink().output.clone());
        }
        let (mut stmts, finish_content) = match parse_result {
            Ok(parsed) => parsed,
            Err(e) => {
                let e = super::type_name_place::place_type_name(e, Some(&preprocessed));
                let e = self.undeclared_ahead_of_failure(e, &preprocessed, |interp, stmts| {
                    interp.check_scope_variables(stmts, false)?;
                    interp.check_routine_forward_vars(stmts)
                });
                let e = super::unit_worries::join(e, unit_warnings);
                // A module the parse already loaded registered its END phasers
                // (ADR-17558), and rakudo runs them when the compile fails
                // afterwards, under `-c` too: report the error first, then END.
                // The mainline was never entered, so its LEAVE phasers do not
                // run.
                self.report_uncaught_early(&e);
                let _ = self.finish_unit(false);
                return Err(e);
            }
        };
        // The program's own revision, for routines it declares (ADR-17287).
        if let Some(path) = self.io.program_path_sym {
            crate::parser::unit_revisions::note_unit_language_revision(
                path,
                &crate::parser::current_language_version(),
            );
        }
        // Finish `$=pod` now that the program's own declarations are known, and
        // before any of them can be observed: the prelude injection below adds
        // statements this compunit never wrote, and a BEGIN/DOC INIT phaser or
        // the mainline itself may read `$=pod`. Built from the *user's*
        // statements only, so an injected prelude role cannot contribute a
        // declarator block.
        // Which lines hold Pod and which the text of a string is known now, and
        // so is which `=finish` ends the unit.
        if crate::parser::unit_layout::known(&preprocessed).is_some_and(|layout| {
            preprocessed.contains("=finish")
                || !layout.has_pods(&self.declarator_docs.pod_block_starts)
        }) {
            self.collect_pod_sources(&preprocessed);
        }
        self.add_pod_declarator_entries_from_stmts(&stmts, unit_docs);
        if let UnitRun::Doc(renderer) = run {
            crate::doc_mode::render_instead(&mut stmts, renderer)?;
        }
        if let Some(content) = finish_content {
            self.env.insert("=finish".to_string(), Value::str(content));
        }
        // Inject builtin prelude role definitions (e.g. the parametric `Rational`
        // role) when the program references them. These are registered through the
        // normal RoleDecl/VM path by prepending their statements to the body.
        // Gated on the PROSE-FREE view of the source: a module named only in a
        // comment or a Pod block must not switch a prelude on (GH #7611).
        let code = crate::runtime::source_code_text::CodeText::from_source(&preprocessed);
        self.declare_unit_data(&preprocessed, &mut stmts);
        crate::runtime::run_prelude::inject_unit_preludes(&code, &mut stmts);
        // Every pass below asks whether a type is lexical (#23539).
        crate::compiler::make_core_named_types_lexical(&mut stmts);
        // Install EVERY END phaser this compunit declares — top-level, inside
        // a block, inside a sub or a method — before the VM runs a single
        // statement, in source order. That is what rakudo does (it installs at
        // compile time), and it is what makes an END run both when the body
        // dies before reaching it and when the block or sub that declares it
        // is never entered at all. Reaching one of these declarations later
        // does not install a second phaser; it only records the scope the body
        // closes over. See `runtime::end_phasers`.
        // `-c` and `--doc` run no END phaser: the unit's mainline never runs.
        // The walk also installs the package symbol of each `our`, which is the
        // compile's work and happens there too.
        // What an `END my $a = 5` declares is the unit's (#24959).
        crate::ast::statement_phasers::lift(&mut stmts);
        if compile_only || matches!(run, UnitRun::Doc(_)) {
            self.preinstall_unit_our_symbols(&stmts);
        } else {
            self.preregister_main_end_phasers(&stmts);
        }
        // A routine a BEGIN-time expression uses before its declaration (#9927):
        // judged before the variable traits leave their declarations.
        self.control.early_routine_use =
            crate::runtime::undeclared_routines::early_begin_time_use(&stmts, |_| false);
        let early_routine = self.control.early_routine_use.clone();
        // So are the traits nothing takes, on each declaration as written.
        let unknown_traits = self.check_mainline_unknown_traits(&stmts);
        crate::runtime::begin_prologue::lift_package_var_traits(&mut stmts);
        crate::runtime::begin_prologue::lift_unit_var_traits(&mut stmts);
        // A call rakudo's optimizer refutes ("Calling f(Str) will never
        // work ...") is a CHECK-time error too (#18874), judged on the
        // statements as written, whose spans index `input`, and
        // before a package body's run-time part leaves the scope of its subs.
        let static_refuted = self.static_refutations(&stmts, input);
        // A term used before its declaration (ADR-15760 Amendment 1, 1b): the
        // run-time part of a package body leaves the scope of the body's enums.
        let premature_term = crate::runtime::undeclared_routines::check_terms_in_source_order(&stmts, |name, uses| {
            self.loaded_uses_bring(name, uses)
        });
        crate::runtime::begin_prologue::split_package_bodies(&mut stmts);
        // A type used before the statement that declares it: judged on the
        // statements in source order, before the phasers move (a CHECK block
        // that names a class declared above it is not a use before it).
        let post_declared = crate::rakuast::post_declared::check(
            &stmts,
            &crate::scope::NameScope::default(),
        );
        // So are the packages the unit leaves undefined.
        let unresolved_packages =
            crate::runtime::unresolved_packages::check_unresolved_packages(&stmts);
        // Also judged as written: the steps below take the phasers out of the
        // scope they stand in (`END $*t; my $*t`).
        let dynamics_in_order =
            crate::runtime::dynamic_postdeclaration::check_dynamic_postdeclaration(&stmts);
        // So are the types its declarations name.
        let undeclared_types = self
            .check_mainline_undeclared_types(&stmts)
            .and(unknown_traits)
            .and(crate::runtime::undeclared_attributes::check_unit_attributes(&stmts))
            .and(crate::runtime::objectless_self::check_objectless_self(&stmts))
            .and(crate::runtime::static_default_check::check_static_defaults(&stmts))
            .and(crate::runtime::role_our_scope_check::check_roles_declare_no_our(&stmts))
            .and(crate::runtime::undeclared_labels::check_undeclared_labels(&stmts))
            .map_err(|err| super::type_name_place::place_type_name(err, Some(&preprocessed)));
        // `my $x will leave { ... }` expands to a scopeless `SyntheticBlock`
        // holding the declaration and its exit phasers. Those phasers belong to
        // the unit's scope, so lift them out where `split_block_phasers` sees
        // them (it only looks at the top-level statements).
        let mut stmts = crate::runtime::resolution_call_sub::lift_will_exit_phasers(stmts);
        crate::ast::prefix_phaser_decls::hoist_enter_terms(&mut stmts);
        let (pre_ph, enter_ph, _success_ph, failure_ph, post_ph, body_main) =
            self.split_block_phasers(&stmts);
        // `-c`: the unit's block is never entered, so none of them runs.
        let (pre_ph, enter_ph, failure_ph, post_ph) = if compile_only {
            Default::default()
        } else {
            (pre_ph, enter_ph, failure_ph, post_ph)
        };
        // A top-level END is dropped from the body outright: it is installed
        // above, and it closes over the unit scope, which is still alive at
        // exit — so there is nothing for the `PhaserEnd` opcode to capture.
        let body_main: Vec<Stmt> = body_main
            .into_owned()
            .into_iter()
            .filter(|stmt| {
                !matches!(
                    stmt,
                    Stmt::Phaser {
                        kind: crate::ast::PhaserKind::End,
                        ..
                    }
                )
            })
            .collect();
        // Reorder phasers: BEGIN (forward), CHECK (reverse), INIT (forward)
        // are moved before the main body within each block scope.
        let mut body_main = body_main;
        // Re-insert ENTER phasers into body_main so they are compiled and
        // executed by the VM instead of the legacy interpreter.  Running them
        // through the interpreter would use a separate variable scope, causing
        // ENTER body assignments to not be visible to the rest of the mainline.
        // The unit's END phasers count from here, after its ENTER and PRE.
        let has_end_phasers = !self.control.main_end_slots.is_empty();
        if has_end_phasers {
            body_main.insert(0, Stmt::MainlineStart);
        }
        if !enter_ph.is_empty() {
            let enter_stmts: Vec<Stmt> = enter_ph
                .into_iter()
                .map(|s| {
                    if let Stmt::Block(body) = s {
                        Stmt::Phaser { spans: Default::default(),
                            kind: crate::ast::PhaserKind::Enter,
                            body,
                            condition: None,
                            end_index: None,
                            bare: false,
                            scope: 0,
                        }
                    } else {
                        s
                    }
                })
                .collect();
            body_main.splice(0..0, enter_stmts);
        }
        // Re-insert top-level PRE/POST phasers the same way (rather than
        // discarding them, which previously made `PRE`/`POST` at the true
        // mainline a silent no-op -- see
        // `todo/tickets/pre-post-phasers-not-enforced-at-mainline.md`).
        // `compile_stmt`'s own `Stmt::Phaser { kind: Pre | Post, .. }` arms
        // (`src/compiler/stmt.rs`) already compile a correct inline
        // `CheckPhaser` assertion wherever such a node appears -- the same
        // mechanism used inside routine bodies -- so no new compiler wiring
        // is needed, only making sure these nodes actually reach the
        // compiler instead of being dropped here. Verified against real
        // `raku`: a `PRE` runs before every other mainline statement (even
        // ones textually preceding it) and a `POST` runs after all of them
        // (even ones textually following it), so both are repositioned to
        // the block boundary rather than left at their textual position.
        //
        // `split_block_phasers` hands PRE/POST back as their original
        // `Stmt::Phaser` nodes (not a bare `Stmt::Block`) precisely so the
        // captured `condition` source text survives to the compiler, which
        // quotes it in `X::Phaser::PrePost`'s message.
        if !pre_ph.is_empty() {
            body_main.splice(0..0, pre_ph);
        }
        if !post_ph.is_empty() {
            body_main.extend(post_ph);
        }
        // Reorder phasers. The unit's BEGIN-time effects move to its head, in
        // source order, as the BEGIN prologue (ADR-0134); CHECK (reverse) and
        // INIT (forward) run before the rest of the mainline.
        // The undeclared-variable check reads the unit in source order: the
        // reorder below moves BEGIN-time declarations (a `sub`, a `class`)
        // to the head, ahead of the lexicals they use. Its verdict is
        // reported with the other CHECK-time ones below.
        let mut forward_vars = self
            .check_scope_variables(&body_main, false)
            .and_then(|()| self.check_routine_forward_vars(&body_main))
            .map_err(|err| {
                super::system_eval_vars::place_undeclared_variable(err, Some(&preprocessed))
            });
        let prologue_len = crate::runtime::phasers::reorder_phasers(&mut body_main);
        // The plain declarations an ENTER may assign go ahead of it, but stay
        // behind the types of the prologue, which may type them.
        crate::ast::prefix_phaser_decls::enter_first(&mut body_main, prologue_len);
        self.update_raku_version_from_parser();
        self.check_eval_param_type_constraints(&body_main)
            .map_err(|err| super::type_name_place::place_type_name(err, Some(&preprocessed)))?;
        self.check_type_capture_inheritance(&body_main)
            .map_err(crate::error_render::untyped_compile_error)?;
        self.preregister_top_level_subs(&body_main)?;
        self.preregister_inline_package_subs(&body_main)?;
        self.types.preregister_routine_enums(
            &crate::runtime::routine_scoped_enums::RoutineEnumCollector::collect(&body_main),
        );
        // Rakudo rejects a call to a routine declared nowhere in the unit at
        // CHECK time, before anything runs (X::Undeclared::Symbols) -- but after
        // the BEGIN-time effects, which ran while the unit was being parsed
        // (ADR-0134 §2.1.5). So a failing check runs the prologue first.
        // A verdict that depends on a conditional `use` comes back as guards
        // that run right after the prologue, which decides the condition
        // (#10331).
        self.premerge_top_level_uses(crate::runtime::main_unit(), &body_main);
        // An undeclared bareword term is the same CHECK-time failure, listed
        // with the undeclared routines (#9768, #20060).
        let (static_refuted, deferred_refutation) =
            super::static_refute_check::defer_past_check_phase(static_refuted, prologue_len, &body_main);
        // rakudo stops at an undeclared variable as it reads it: only a type its
        // grammar needs can be missed ahead of it.
        let variable_first = early_routine.is_none()
            && match (&forward_vars, &undeclared_types) {
                (Err(variable), Err(other)) => {
                    !super::type_name_place::refuses_a_type_name(other)
                        || super::type_name_place::is_undeclared_ahead_of_type(variable, other, &preprocessed)
                }
                (Err(_), Ok(())) => true,
                (Ok(()), _) => false,
            };
        let (undeclared_types, not_reached) = match variable_first {
            true => (std::mem::replace(&mut forward_vars, Ok(())), undeclared_types.err()),
            false => (undeclared_types, None),
        };
        let checked = undeclared_types
            .and_then(|()| match self
                .check_undeclared_symbols_with_guards(&body_main)
                .map_err(|err| super::type_name_place::infix_behind_undeclared(err, &preprocessed, &|word| {
                    self.types.suggest_routine_names_including(word, &Default::default())
                }))
            {
                // rakudo stops at an undeclared variable while it parses, and
                // lists the undeclared routines after that.
                // A value the compile needs at once is missed before them.
                Err(_) if early_routine.as_ref().is_some_and(|early| early.undeclared) => {
                    Ok(Vec::new())
                }
                Err(_) if forward_vars.is_err() => std::mem::replace(&mut forward_vars, Ok(())).map(|()| Vec::new()),
                symbols => symbols,
            })
            .and_then(|guards| {
                dynamics_in_order?;
                post_declared?;
                premature_term?;
                if let Some(early) = early_routine {
                    return Err(early.error(Some(&preprocessed)));
                }
                static_refuted?;
                unresolved_packages?;
                forward_vars?;
                Ok(guards)
            });
        let (begin_prologue, head_len) = match checked {
            Ok(guards) => {
                self.emit_parse_warnings(unit_warnings);
                if let Some(refutations) = deferred_refutation {
                    crate::unit_diagnostics::defer_refutations(refutations);
                }
                let end = prologue_len + guards.len();
                body_main.splice(prologue_len..prologue_len, guards);
                // Everything before this marker runs at BEGIN time in rakudo,
                // while the unit is still being compiled (#10977).
                if end > 0 {
                    body_main.insert(end, Stmt::BeginPrologueEnd);
                }
                // The closures `$*CU.add-check-code` queued run after the
                // unit's CHECK phasers (which follow the marker), before INIT.
                // Only a unit with BEGIN-time effects can have queued any.
                if end > 0 {
                    // Declarations the reorder left among the CHECK phasers
                    // (`my $v = 1;`) must not end the run early: it goes after
                    // the last CHECK phaser.
                    let checks = body_main[end + 1..]
                        .iter()
                        .rposition(|stmt| {
                            matches!(
                                stmt,
                                Stmt::Phaser {
                                    kind: crate::ast::PhaserKind::Check,
                                    ..
                                }
                            )
                        })
                        .map_or(0, |last| last + 1);
                    body_main.insert(end + 1 + checks, Stmt::RunCheckCode);
                } else if let Some(last) = body_main.iter().rposition(|stmt| {
                    matches!(
                        stmt,
                        Stmt::Phaser {
                            kind: crate::ast::PhaserKind::Check,
                            ..
                        }
                    )
                }) {
                    // No BEGIN-time effects, but a CHECK phaser may queue
                    // check code or `$*CU.add-sorry` all the same: the unit's
                    // compile phase ends after the last one.
                    body_main.insert(last + 1, Stmt::RunCheckCode);
                } else if crate::unit_source_text::has_queued_check_code() {
                    // Neither, but a `BEGIN` the parse ran queued check code:
                    // it runs before the mainline.
                    body_main.insert(0, Stmt::RunCheckCode);
                }
                (end > 0, if end > 0 { end + 1 } else { 0 })
            }
            Err(err) => {
                if prologue_len > 0
                    && let Err(e) = self.run_begin_prologue_only(&body_main[..prologue_len])
                    // The declaration the check refused is in it too.
                    && e.message != err.message
                    && not_reached.is_none_or(|other| other.message != e.message)
                    && !super::type_name_place::is_undeclared_ahead(&err, &e, &preprocessed)
                {
                    return Err(crate::runtime::undeclared_routines::at_compile_time(
                        e,
                        self.current_source_line(),
                    ));
                }
                return Err(super::unit_worries::join(err, unit_warnings));
            }
        };
        if compile_only {
            // `-c`: what is left of the unit is the BEGIN prologue, the CHECK
            // phasers (reordered ahead of INIT and the mainline above), the
            // subs and types hoisted ahead of them and the check code they run.
            let rest = body_main.split_off(head_len.min(body_main.len()));
            body_main.extend(crate::runtime::compile_only::compile_time_rest(rest));
        }
        let mut compiler = crate::compiler::Compiler::new();
        compiler.set_current_package(self.current_package());
        compiler.is_mainline = true;
        compiler.lexical_scope_known = true;
        compiler.unit_tail_sinks = sink_tail;
        compiler.defer_unit_lexical_use_sets(&body_main, false);
        // A sunk tail expression or call is sunk by its own `SinkPop`; the
        // checks on `last_value` below are only for the other tail forms.
        let tail_sunk_by_code =
            sink_tail && matches!(body_main.last(), Some(Stmt::Expr(_) | Stmt::Call { .. }));
        let (code, compiled_fns) = compiler.compile(&body_main);
        // Seed the escaping-our-sub lexical names from the compiled top-level code
        // (and its nested closures), so a free-variable read inside such an `our`
        // sub resolves through the persisted shared cell — known BEFORE the
        // declaring block runs. See `escaping_our_lexical_names`.
        self.collect_escaping_our_lexical_names(&code);
        // CP-3 collapse: the Interpreter *is* the bytecode VM now, so run the
        // compiled mainline directly (outermost run → fresh registers) instead of
        // the `mem::take(self)` + `VM::new` + `*self = interp` ping-pong.
        let outer_prologue_pending =
            std::mem::replace(&mut self.control.begin_prologue_pending, begin_prologue);
        // The program's own mainline runs once, like a loaded module's, so a
        // routine it registers at its top level keeps its clone id off the
        // frame env too (ADR-0084 §2 group 1, #7817).
        let outer_unstarted =
            std::mem::replace(&mut self.control.mainline_unstarted, has_end_phasers);
        let body_result = {
            let _taker = crate::compiler::Compiler::takes_succeed_calls(&body_main)
                .then(crate::runtime::when_clause_depth::SucceedTakerGuard::new);
            self.run_program_mainline(|interp| interp.run_top(&code, &compiled_fns))
        };
        if std::mem::replace(&mut self.control.mainline_unstarted, outer_unstarted) {
            self.control.drop_main_end_phasers();
        }
        // The unit ran its CHECK-rewritten tree in place of this program
        // (#17501), whose own LEAVE phasers ran there.
        let superseded = std::mem::take(&mut self.control.mainline_superseded);
        // A worker's `exit` interrupted the mainline (ADR-11617): the program
        // ends as if the mainline had called `exit` there. Whatever the
        // interrupted op left behind (an `await` that gave up on its promise)
        // is not an error of the program's.
        let body_result = if self.control.adopt_pending_worker_exit(false) {
            body_result.or(Ok(None))
        } else {
            body_result
        };
        let failed_at_begin_time = std::mem::replace(
            &mut self.control.begin_prologue_pending,
            outer_prologue_pending,
        );
        // An error the BEGIN prologue raised is a compile-time failure in
        // rakudo: the unit never finished compiling, so neither its END
        // phasers nor the rest of program exit run -- the same as the
        // statically detected undeclared-routine error above (#10977).
        if failed_at_begin_time && let Err(e) = body_result {
            return Err(crate::runtime::undeclared_routines::at_compile_time(
                e,
                self.current_source_line(),
            ));
        }
        // A `when`/`default` succeed that reaches all the way out here has no
        // enclosing topicalizer, bare block, `if` branch, loop body, or sub
        // call left to absorb it (each of those already catches its own --
        // see `with_succeed_barrier`'s doc comment and
        // `vm_closure_dispatch.rs`'s sub-call boundary) -- so the
        // compilation unit itself is the terminal boundary Raku uses: the
        // mainline simply ends right there, silently, with whatever value
        // the matched `when` carried (nothing further runs; verified against
        // real `raku`, which prints nothing at all for
        // `$_ = True; my $a = do when .so { "foo" }; say $a;`). `run_top`'s
        // only caller is this true outermost mainline run (a nested EVAL,
        // sub body, or loop iteration never reaches this function -- see its
        // own doc comment), so catching it here cannot mask a succeed that
        // was meant for an enclosing scope.
        //
        // A succeed that reaches here from a mainline with no `when`/`default`
        // of its own was raised by an explicit `succeed` (in a routine the
        // mainline called, say) with no clause to leave: rakudo reports that as
        // `X::ControlFlow` "succeed without when clause" rather than ending the
        // program silently.
        let body_result = match body_result {
            // A trapped `exit` (a `&*EXIT` hook ran) leaves the block it was
            // called in; at the mainline that ends the unit silently, with
            // status 0 and the END phasers still to run.
            Err(e) if e.is_leave && e.leave_callable_id().is_none() => Ok(e.return_value),
            Err(e) if e.is_succeed() || e.is_succeed_call() => {
                if crate::compiler::Compiler::body_has_toplevel_when(&body_main) {
                    Ok(e.return_value)
                } else {
                    Err(RuntimeError::control_flow_illegal(
                        crate::value::Control::Succeed,
                        "succeed",
                        "when clause",
                    ))
                }
            }
            other => other,
        };
        // Rakudo calls `sub MAIN` from the end of the mainline, so the file's
        // own LEAVE/KEEP/UNDO phasers of a program that declares one run after
        // `MAIN` returns (#15407); `defer_exit_phasers` holds them until then.
        let main_in_package = self.unit_package_holds_main(&body_main);
        let defer_exit_phasers = body_result.is_ok()
            && !self.eval.explicit_run_main
            && !main_in_package
            && body_main.iter().any(|s| {
                matches!(s, Stmt::SubDecl { name, multi: false, .. } if *name == crate::sym!("MAIN"))
            });
        let queue_result = if defer_exit_phasers || superseded {
            Ok(())
        } else {
            // The mainline is sunk, so it has no value for a `KEEP`: `UNDO`
            // runs however it ends.
            self.run_block_raw(&failure_ph)
        };
        if queue_result.is_err() && body_result.is_ok() {
            queue_result?;
        }

        // If the main body failed (e.g. die), run END phasers before propagating.
        // `finish()`'s own error must not replace `e`: under `Test`, a mainline
        // exception leaves the plan short, so `finish()` returns the "Test
        // failures" plan-mismatch error — and propagating that instead swallowed
        // the exception the user actually needs to see, leaving only
        // `# You planned N test, but ran M`. Raku prints the exception first and
        // the plan diagnostic after, so keep `finish()`'s side effects (the
        // diagnostics it writes and the exit code it sets) and drop its error.
        // An `exit` that ran inside a CATCH handler (or anywhere else on the
        // way out of a `die`) ends the program on the spot: the exception that
        // was unwinding when it was requested is not reported and does not
        // change the status (rakudo: `{ die "x"; CATCH { exit } }` is status 0).
        if let Err(e) = &body_result
            && self.control.is_halted()
            && e.exception.is_some()
            && Self::is_inline_catchable(e)
        {
            self.finish()?;
            return Ok(self.io.output_sink().output.clone());
        }
        if let Err(e) = body_result {
            self.report_uncaught_early(&e);
            let _ = self.finish();
            return Err(e);
        }

        let last_value = body_result.unwrap();
        // Raku sinks the mainline's final statement value. When that tail is a
        // fresh rvalue (a method/sub call or `EVAL`) whose value is an unhandled
        // Failure, sinking it throws — e.g. a bare `@a.pop` on an empty Array,
        // `"abc".Int`, or a bare `EVAL` that fails. Non-tail statements already
        // sink via `SinkPop`; the tail compiles to `SetTopic` so it can escape as
        // an `EVAL`/`do`-block value, so the genuine top-level trips it here. A
        // container-wrapped tail (`my $x = @a.pop`, a bare `$x`) does NOT trip,
        // matching Raku, so only fresh-rvalue tail forms are checked.
        if !tail_sunk_by_code
            && tail_stmt_sinks_fresh_rvalue(&body_main)
            && let Some(v) = last_value.as_ref()
            && let Some(err) = self.failure_to_runtime_error_if_unhandled(v)
        {
            let err = match self.throw_failed_control(v, false) {
                Some(Err(thrown)) => thrown,
                _ => err,
            };
            // Keep this error over `finish()`'s (see the mainline-failure arm above).
            let _ = self.finish();
            return Err(err);
        }
        // Raku also DRAINS the sunk tail when it is a side-effecting lazy Seq:
        // `(while $++ < 2 { 42.say; 43 }).map: *.say` as the program's final
        // statement must run its pipeline (non-tail statements drain via the
        // SinkPop/Pop LazyList arms). Restricted to safely-finite sources — a
        // finite-bottomed map/grep pipe or a plain (non-`lazy`) gather
        // coroutine; a `.cache` view or a genuinely-lazy list stays undrained.
        if !tail_sunk_by_code && tail_stmt_sinks_fresh_rvalue(&body_main) {
            let drain = last_value.as_ref().and_then(|v| match v.view() {
                crate::value::ValueView::LazyList(ll)
                    if !ll.is_cached_no_sink()
                        && ((ll.lazy_pipe.is_some() && ll.pipe_bottoms_out_finite())
                            || (ll.coroutine.is_some() && !ll.is_genuinely_lazy())) =>
                {
                    Some(ll.clone())
                }
                _ => None,
            });
            if let Some(ll) = drain
                && let Err(e) = self.force_lazy_list_vm(&ll)
            {
                // Keep this error over `finish()`'s (see the mainline-failure arm above).
                let _ = self.finish();
                return Err(e);
            }
            // ADR-0058: the same rule for a `.map`/`.grep` Seq whose callback
            // has not run yet — `(1,2,3).map({ die "oh noes" })` as a whole
            // program must die (`roast/integration/weird-errors.t`).
            if let Some(v) = last_value.clone()
                && let Err(e) = self.sink_map_grep_seq(&v)
            {
                let _ = self.finish();
                return Err(e);
            }
        }
        // Only store last_value if _ was actually set during this execution
        // (not inherited from a previous REPL line)
        self.eval.last_value = last_value;

        // Check for unresolved package/class stubs (X::Package::Stubbed)
        self.types.check_unresolved_stubs()?;

        // Auto-call MAIN sub if defined, with CLI argument parsing. Skipped when
        // the program already drove MAIN itself via an explicit `RUN-MAIN`, and
        // when the mainline called `exit`: `exit` terminates the process, so a
        // MAIN (or its usage message and exit code 2) must not run afterwards.
        // Without the `halted` guard, `sub MAIN(Str :$r!) { }; exit 0` printed
        // `Usage:` and exited 2 where raku exits 0 silently — which also made
        // `use <dist>; exit 0` an unusable probe for the dist-compatibility sweep,
        // since every dist exporting a MAIN dispatched it.
        let main_result = if !compile_only
            && !self.eval.explicit_run_main
            && !main_in_package
            && !self.control.is_halted()
        {
            self.dispatch_main(&compiled_fns)
        } else {
            Ok(())
        };
        if defer_exit_phasers && !self.control.is_halted() {
            // An `exit` leaves no scope, so it skips them.
            let queue_result = self.run_block_raw(&failure_ph);
            if main_result.is_ok() {
                queue_result?;
            }
        }
        if let Err(e) = main_result {
            let _ = self.finish();
            return Err(e);
        }
        // `-c` on a unit that compiled: rakudo runs no END phaser, not even
        // one a module the compile loaded registered (#18921). A failed
        // compile still runs them (above).
        if compile_only {
            self.control.skip_end_phasers = true;
        }
        self.finish()?;
        // GC program-end collect: deliver DESTROY for leaked cycles. Skipped
        // when nothing can observe it (no DESTROY classes, no gc log/verify/
        // stats) — see `gc::collect_at_program_end`.
        crate::gc::collect_at_program_end(self.types.registry_has_destroy_methods());
        Ok(self.io.output_sink().output.clone())
    }




    pub(super) fn run_block(&mut self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        self.run_block_with(stmts, None, false)
    }

    /// [`Self::run_block`] for a module's mainline: its main body is compiled
    /// through the compiled-bytecode cache when `slot` names the module
    /// (ADR-11756). Phaser queues compile as usual. A module with no block
    /// phasers is run without its AST being decoded at all when the cache
    /// serves its compile (ADR-12026 §2.1).
    pub(super) fn run_module_block(
        &mut self,
        ast: &super::module_load_facts::ModuleAst,
        has_block_phasers: bool,
        slot: Option<super::module_bytecode::ModuleCodeSlot>,
    ) -> Result<(), RuntimeError> {
        match slot {
            Some(slot) if !has_block_phasers && !ast.is_empty() => {
                let (code, fns, plan, hit) = self.compile_module_mainline(
                    super::module_bytecode::MainlineBody::Module(ast),
                    &slot,
                )?;
                self.run_module_mainline_maybe_deferred(code, fns, plan, hit)
            }
            slot => self.run_block_with(ast.stmts()?, slot, true),
        }
    }

    /// Run a module's compiled mainline; one the precompilation cache served
    /// defers its plain routine registrations to the first lookup of each
    /// name (ADR-21203).
    fn run_module_mainline_maybe_deferred(
        &mut self,
        code: crate::opcode::CompiledCode,
        fns: crate::opcode::CompiledFns,
        plan: Option<crate::runtime::begin_replay::Plan>,
        hit: bool,
    ) -> Result<(), RuntimeError> {
        if !hit || crate::runtime::function_table_pending::eager_registration() {
            return self.run_module_mainline_code(&code, &fns, plan);
        }
        let code = std::sync::Arc::new(code);
        let fns = std::sync::Arc::new(fns);
        let saved = self.module.registration_deferral.replace(
            crate::runtime::function_table_pending::RegistrationDeferral {
                code: code.clone(),
                fns: fns.clone(),
                documented: std::mem::take(&mut self.module.next_mainline_doc_names),
                class_sub_chunk: None,
            },
        );
        let ran = self.run_module_mainline_code(&code, &fns, plan);
        self.module.registration_deferral = saved;
        ran
    }

    /// Run a module's compiled mainline under its BEGIN record/replay plan
    /// (ADR-18012 S1): a run that finishes stores the log it recorded.
    // Cost: the mainline's, plus the log's encoding when one is recorded.
    fn run_module_mainline_code(
        &mut self,
        code: &crate::opcode::CompiledCode,
        fns: &crate::opcode::CompiledFns,
        plan: Option<crate::runtime::begin_replay::Plan>,
    ) -> Result<(), RuntimeError> {
        let guard = crate::runtime::begin_replay::begin_mainline(code, plan);
        let parent_twins = self.dispatch.begin_multi_twin_mainline(code);
        let ran = self.run_compiled_block_raw(code, fns);
        self.dispatch.end_multi_twin_mainline(code, parent_twins);
        guard.finish(ran.is_ok());
        ran
    }

    /// Run `stmts` with their block phasers. `module_unit`: they are a
    /// module's mainline, whose main body compiles as one with or without a
    /// cache `slot` (`compile_module_mainline_uncached`).
    pub(super) fn run_block_with(
        &mut self,
        stmts: &[Stmt],
        slot: Option<super::module_bytecode::ModuleCodeSlot>,
        module_unit: bool,
    ) -> Result<(), RuntimeError> {
        let (pre_ph, enter_ph, success_ph, failure_ph, post_ph, body_main) =
            self.split_block_phasers(stmts);
        // Run PRE phasers (before ENTER)
        for pre in &pre_ph {
            let (body, condition) = crate::runtime::resolution_call_sub::phaser_body_and_condition(pre);
            let result = self.eval_block_value(&[Stmt::Block(body.to_vec())])?;
            if !result.truthy() {
                return Err(crate::runtime::phaser_prepost_error(true, condition));
            }
        }
        let mut body_main = body_main;
        if !enter_ph.is_empty() {
            let our_decls = crate::runtime::resolution_call_sub::take_bare_decls(body_main.to_mut());
            self.run_block_raw(&our_decls)?;
        }
        self.run_block_raw(&enter_ph)?;
        let body_result = match &slot {
            Some(slot) if !body_main.is_empty() => {
                let (code, fns, plan, hit) = self.compile_module_mainline(
                    super::module_bytecode::MainlineBody::Split(&body_main),
                    slot,
                )?;
                self.run_module_mainline_maybe_deferred(code, fns, plan, hit)
            }
            _ if module_unit && !body_main.is_empty() => {
                let (code, fns) = self.compile_module_mainline_uncached(&body_main);
                self.run_compiled_block_raw(&code, &fns)
            }
            _ => self.run_block_raw(&body_main),
        };
        let queue_res = if should_run_success_queue_raw(&body_result, self.env.get("_")) {
            self.run_block_raw(&success_ph)
        } else {
            self.run_block_raw(&failure_ph)
        };
        // Run POST phasers (after LEAVE, in reverse source order)
        // Set $_ to the return value so POST can check it
        if !post_ph.is_empty() {
            let ret_val = match &body_result {
                Ok(()) => self.env.get("_").cloned().unwrap_or(Value::NIL),
                Err(e) => e.return_value.clone().unwrap_or(Value::NIL),
            };
            let saved_topic = self.env.get("_").cloned();
            self.env.insert("_".to_string(), ret_val);
            let post_res = self.run_post_phasers(&post_ph);
            if let Some(t) = saved_topic {
                self.env.insert("_".to_string(), t);
            }
            if post_res.is_err() && body_result.is_ok() && queue_res.is_ok() {
                return post_res;
            }
            // POST failure should override a successful return but not a body error
            if post_res.is_err()
                && queue_res.is_ok()
                && matches!(&body_result, Err(e) if e.return_value.is_some())
            {
                return post_res;
            }
        }
        if queue_res.is_err() && body_result.is_ok() {
            return queue_res;
        }
        body_result
    }

    /// Run POST phasers (already in reverse source order). Each phaser's result
    /// is checked; if falsy, an X::Phaser::PrePost error is returned immediately.
    fn run_post_phasers(&mut self, post_ph: &[Stmt]) -> Result<(), RuntimeError> {
        for post in post_ph {
            let (body, condition) = crate::runtime::resolution_call_sub::phaser_body_and_condition(post);
            let result = self.eval_block_value(&[Stmt::Block(body.to_vec())])?;
            if !result.truthy() {
                return Err(crate::runtime::phaser_prepost_error(false, condition));
            }
        }
        Ok(())
    }

    /// The compiler an on-the-fly block compile starts from, seeded with what
    /// it needs to know about the running code, and the compilation unit the
    /// result belongs to. Shared by [`Self::compile_block_raw`] and the module
    /// mainline compile, whose cache records exactly these inputs
    /// (`module_bytecode`).
    // Cost: O(1).
    pub(crate) fn block_compiler(
        &self,
    ) -> (crate::compiler::Compiler, Option<crate::symbol::Symbol>) {
        let mut compiler = crate::compiler::Compiler::new();
        // A phaser body (`END { rmtree($d) }`) or a class body compiled on the
        // fly calls what the `use`s around the running code imported.
        compiler.seed_lexical_import_chain(self.eval_lexical_import_chain());
        compiler.is_routine = !self.routine_stack.is_empty();
        compiler.lexically_in_routine = !self.routine_stack.is_empty();
        // The outermost compilation unit is the mainline: placeholder variables
        // ($^x, @_, ...) appearing here are outside any sub or block.
        compiler.is_mainline = self.routine_stack.is_empty();
        compiler.set_current_package(self.current_package());
        // `$?PACKAGE`/`$?MODULE` resolve to the *lexical* package the routine was
        // declared in, not `current_package` (which is reset to GLOBAL during a
        // method body re-compile to avoid falsely qualifying class-level `my`
        // vars). Seed `enclosing_package` from the active routine frame's clean
        // package name — matching `compile_block_value` — so a re-compiled method
        // body (e.g. a role submethod invoked via WALK) keeps the correct
        // `$?PACKAGE`. `enclosing_package` only feeds `$?PACKAGE`/`$?MODULE`, so
        // this does not affect call/variable qualification.
        if let Some(frame) = self.routine_stack.last() {
            compiler.enclosing_package = Some(frame.package.resolve());
        }
        // Resolve distribution context: prefer the current one, then look up
        // by the current package name in case we're running a function body
        // from a module that had a distribution.
        compiler.current_distribution = self.module.current_distribution.clone().or_else(|| {
            self.module
                .world.package_distributions.read()
                .get(&self.current_package())
                .cloned()
        });
        // ADR-0106 Slice 0: an on-the-fly compile belongs to the unit whose
        // code triggered it -- `?FILE`, which a module body scopes to its own
        // path. `enter(None)` inherits the ambient unit rather than clearing
        // it, so a chunk compiled with no `?FILE` in scope still names a file.
        let compile_unit =
            crate::unit_source_file::current().or_else(|| self.current_source_file_sym());
        (compiler, compile_unit)
    }

    /// Compile a raw statement block with the same compiler context as
    /// `run_block_raw` (mainline placeholder scope, current package,
    /// distribution), without executing it. Pure compilation — touches no `env`
    /// and runs no user code — so the VM can call it without an env loan and then
    /// execute the result in-place via `VM::run_nested` (CP-3 collapse PoC),
    /// avoiding the `mem::take`/`VM::new` ping-pong.
    pub(crate) fn compile_block_raw(
        &self,
        stmts: &[Stmt],
    ) -> (crate::opcode::CompiledCode, crate::opcode::CompiledFns) {
        self.compile_block_raw_in(stmts, false)
    }

    /// [`Self::run_block_raw`] for a statement of a role body, which a role's
    /// registration or composition runs on its own: it compiles as a role
    /// body's, so a `sub` it declares has the role body, not the program
    /// scope, as its lexical outer, and reads the composition's type captures
    /// through the frames that call it, as the role's methods do (#19980).
    // Cost: O(n), n = size of the statement.
    pub(crate) fn run_role_body_stmt(&mut self, stmt: &Stmt) -> Result<(), RuntimeError> {
        if let Some(done) = self.register_role_body_proto_token(stmt) {
            return done;
        }
        let (code, compiled_fns) = self.compile_block_raw_in(std::slice::from_ref(stmt), true);
        self.run_compiled_block_raw(&code, &compiled_fns)
    }

    // Cost: O(n) in the body.
    fn compile_block_raw_in(
        &self,
        stmts: &[Stmt],
        role_body: bool,
    ) -> (crate::opcode::CompiledCode, crate::opcode::CompiledFns) {
        let (mut compiler, compile_unit) = self.block_compiler();
        compiler.static_class_hidden = self.current_class_is_hidden();
        if role_body {
            compiler.enter_role_body();
            // The body's other statements are compiled apart from this one.
            compiler.set_detached_from_scopes();
        }
        let _unit_file = crate::unit_source_file::UnitSourceFileGuard::enter(compile_unit);
        let (mut code, mut fns) = compiler.compile(stmts);
        if crate::precomp_codec::roundtrip_enabled() {
            // A diagnostic mode: a codec that cannot reproduce a chunk must
            // stop the run loudly rather than execute something else.
            match crate::precomp_codec::roundtrip(code, fns) {
                Ok(decoded) => (code, fns) = decoded,
                Err(msg) => {
                    eprintln!("{msg}");
                    std::process::exit(70);
                }
            }
        }
        self.lexicals.inherit_frame_lexical_for_body(stmts, &mut code, &mut fns);
        (code, fns)
    }

    /// Interface context for class bodies compiled after registration,
    /// including augment bodies.
    // Cost: O(n), n = current package name bytes.
    pub(super) fn current_class_is_hidden(&self) -> bool {
        self.types.registry().hidden_classes.contains(self.current_package_sym().as_str())
    }

    pub(crate) fn run_block_raw(&mut self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        if stmts.is_empty() {
            return Ok(());
        }
        let (code, compiled_fns) = self.compile_block_raw(stmts);
        self.run_compiled_block_raw(&code, &compiled_fns)
    }

    /// [`Self::run_block_raw`] for a statement of a package body that names the
    /// body's own `my` variables (`lexicals`): the package the statement runs
    /// under must not qualify them, or `$b = 6` after `my $b = 1` in a role
    /// body writes a stray `R::b` and never the variable the role's methods
    /// closed over (#14616).
    ///
    /// The statement is a role body's, so it compiles as one: a `sub` it
    /// declares has the role body, not the program scope, as its lexical
    /// outer, and reads the composition's type captures through the frames
    /// that call it, as the role's methods do (#19980).
    // Cost: O(n + l), n = size of the statement, l = number of lexicals.
    pub(crate) fn run_block_raw_with_body_lexicals(
        &mut self,
        stmts: &[Stmt],
        lexicals: &std::collections::HashSet<String>,
    ) -> Result<(), RuntimeError> {
        if stmts.is_empty() {
            return Ok(());
        }
        let (mut compiler, compile_unit) = self.block_compiler();
        compiler.static_class_hidden = self.current_class_is_hidden();
        compiler.package_body_lexicals = lexicals.clone();
        compiler.body_statement_unit = true;
        compiler.enter_role_body();
        let _unit_file = crate::unit_source_file::UnitSourceFileGuard::enter(compile_unit);
        let (mut code, mut fns) = compiler.compile(stmts);
        self.lexicals.inherit_frame_lexical_for_body(stmts, &mut code, &mut fns);
        self.run_compiled_block_raw(&code, &fns)
    }

    /// [`Self::run_block_raw`]'s precompiled-chunk twin (ADR-0019 D6-3d):
    /// same execution/writeback semantics, but takes an already-compiled
    /// `CompiledCode`/`CompiledFns` pair (e.g. a `ClassBodyOp` arm's
    /// `CompiledDeclExpr`) instead of compiling `stmts` on the fly on every
    /// call. Split out so both paths share the free-var-writeback drain
    /// instead of duplicating it.
    pub(crate) fn run_compiled_block_raw(
        &mut self,
        code: &crate::opcode::CompiledCode,
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> Result<(), RuntimeError> {
        // CP-3 collapse: run the compiled block re-entrantly in place (no
        // `mem::take(self)` + `VM::new` ping-pong), exactly like the VM-side
        // `vm_run_block_raw`. `run_nested` saves/resets/restores the per-execution
        // registers and flags env_dirty so the outer locals re-sync from env.
        let published = self.publish_shadowed_body_lexicals(code);
        let result = self.run_nested_declaration_body(code, compiled_fns);
        self.withdraw_shadowed_body_lexicals(published);
        // Slice F (env<->locals coherence): a deferred class/role body that
        // mutates an outer lexical (`class C { $tracker = 99 }`) writes it into
        // `env` by name; record those names so the caller (the class/role
        // registration opcode, which holds the outer `code`) writes them through
        // to the outer frame's local slots, dropping the dependency on the
        // reverse pull. The topic is excluded as a per-call alias. Mirrors the
        // VM-side `vm_run_block_raw`.
        // A class/role body runs with `current_package` set to the package name,
        // so a write to an outer lexical `$tracker` is recorded in
        // `free_var_writes` as the qualified `Pkg::tracker` even though the
        // caller's local slot (and the copied-back env entry) is the bare
        // `tracker`. Strip the active package prefix so the drain matches the
        // caller slot.
        //
        // Use the retain-on-miss caller-var list (`record_caller_var_writeback`),
        // not the drop-on-miss `pending_rw_writeback_sources`: this body does not
        // always run one hop away from the frame that owns the outer lexical. A
        // role punned during method dispatch (`ensure_role_punned_to_class`,
        // reached from a bare `Role.method` call arbitrarily deep inside
        // `call_method_with_values`) runs this same body, but the actual method
        // dispatch that follows composition is an intervening call whose own
        // `call_compiled_method` unconditionally clears
        // `pending_rw_writeback_sources` before the outer call site ever drains
        // it — silently dropping the write (#8862). The retain-on-miss list
        // survives that intervening call and is claimed by whichever frame's
        // call site actually owns the slot, exactly like the `where`-clause /
        // `EVAL` carriers in `resolution_eval.rs` that record free-var writes
        // the same way.
        let pkg_prefix = {
            let pkg = self.current_package();
            if crate::qualified::is_global_name(&pkg) {
                String::new()
            } else {
                format!("{pkg}::")
            }
        };
        for sym in &code.free_var_writes {
            sym.with_str(|fname| {
                let unqualified = if !pkg_prefix.is_empty() {
                    fname.strip_prefix(&pkg_prefix).unwrap_or(fname)
                } else {
                    fname
                };
                // The block's own `our` declarations are written through
                // their package key (`our @X` in module `M` writes
                // `@M::X`, recorded in `our_locals`), so they reach
                // `free_var_writes` although no caller owns them: no frame
                // would ever claim such a name, and the retain-on-miss list
                // would keep it for the rest of the run. A module exporting
                // ~300 `our` arrays left ~300 such names that every later
                // call return had to look at (#19324).
                let own_our = code.our_locals.iter().any(|(_, key)| key == fname);
                if !own_our && unqualified != "_" && unqualified != "@_" && unqualified != "%_" {
                    self.record_caller_var_writeback(unqualified);
                }
            });
        }
        self.run_pending_instance_destroys()?;
        result.map(|_| ())
    }

    pub(super) fn finish(&mut self) -> Result<(), RuntimeError> {
        self.finish_unit(true)
    }

    /// [`Self::finish`], with the mainline's LEAVE phasers run only when
    /// `mainline_entered`: a unit whose compile failed never entered it.
    fn finish_unit(&mut self, mainline_entered: bool) -> Result<(), RuntimeError> {
        // On wasm a fire-and-forget `start` block is a task nobody pumped: it is
        // still sitting on the cooperative scheduler's queue. Run it here, at the
        // same point a native build would collect a finished thread's output, so
        // `start { say "hi" }` prints instead of silently evaporating.
        #[cfg(target_arch = "wasm32")]
        crate::wasm_sched::drain_ready();
        // Drain any output produced by fire-and-forget `start` threads that was
        // never collected by an `await` (those drain on join). A `start` block
        // that ran to a `say` and then blocked/exited still left its text in the
        // shared buffer; at program exit it must reach real stdout, matching Raku
        // where completed thread output is not lost.
        self.io.drain_shared_thread_output();
        // A worker's `exit` still pending is adopted here at the latest; one
        // that arrives after this point ends the process directly (ADR-11617).
        self.control.adopt_pending_worker_exit(true);
        // LEAVE phasers a top-level `use` attached to the main compunit
        // (`runtime::attach_target`): the mainline is left before END runs.
        // An `exit` leaves no scope in raku, so it skips them.
        let mainline_leave = if self.control.halted || !mainline_entered {
            Ok(())
        } else {
            self.run_mainline_leave_phasers()
        };
        if !self.control.end_phasers.is_empty() && !self.control.skip_end_phasers {
            // Rakudo latches the process status at the *first* `exit`
            // (`the-end-is-nigh`): an `exit` raised while one is already
            // unwinding still ends the block it runs in, but it neither
            // overwrites the status nor stops the END phasers that have not run
            // yet. So `END { exit 7 }` decides the status of a program that ends
            // on its own, and is status-inert in a program that already said
            // `exit 42` — while the *other* END phasers run either way.
            let exit_already_requested = self.control.halted;
            let saved_exit_lock = self.control.exit_status_locked;
            self.control.exit_status_locked = exit_already_requested;
            // Clear halted flag so END phasers can execute even after exit()
            self.control.halted = false;
            // Run in reverse *install* order, which is not the registration
            // order: the main compunit's top-level ENDs are registered eagerly
            // above, before any `use` has loaded a module. `EndPhaser::order`
            // records where rakudo would have installed each one; the sort is
            // stable, so phasers within one class keep their registration
            // order. See `end_order`.
            let mut phasers = self.control.end_phasers.clone();
            phasers.sort_by_key(|p| p.order);
            // Save the env state before any END phasers run.  This lets us
            // distinguish between variables set by prior END phasers (which
            // should propagate) and stale captured values (which should not
            // override live values).
            // A `my $*x` of the mainline dies with its frame: rakudo runs END
            // with no caller chain, so `$*x` there is the process-level value
            // (or undefined), not the mainline's lexical dynamic.
            let dead_dynamics = self.drop_mainline_lexical_dynamics();
            let original_env = self.env.clone();
            // rakudo runs END after the mainline's warning handler is gone, so
            // an unhandled `warn` (explicit, or an uninitialized-value
            // warning) is swallowed in every END body; only a CONTROL handler
            // the body installs itself sees it. Suppression models exactly
            // that: it still lets a handler registered after this point run.
            let warn_mark = self.io.warn_suppression_mark();
            self.push_warn_suppression();
            // rakudo runs every END phaser even when one dies, then reports
            // the collected exceptions; they do not change the exit status.
            let mut end_errors: Vec<RuntimeError> = Vec::new();
            for phaser in phasers.iter().rev() {
                let (body, captured_env, package) = (&phaser.body, &phaser.env, &phaser.package);
                // Track which keys are being added from captured env
                // (not already present) so we can remove them after.
                let mut overlay_keys: Vec<String> = Vec::new();
                // Overlay the captured lexical env on top of the current one.
                // The captured copy only wins for a name whose declaring scope
                // is gone: either it is absent from the exit-time env entirely,
                // or it was frozen when its scope died (`dead_keys`), so the
                // live same-named variable is a *different* one. Every other
                // captured name still refers to a live variable, and Raku's
                // END — a closure over the container — sees that variable's
                // final value, so the live value wins there.
                for (k, v) in captured_env.iter() {
                    // A dynamic is looked up through callers, never captured: no
                    // frame calls an END, so the declaring block's `my $*x` is gone.
                    if dead_dynamics.contains(k)
                        || k.with_str(|s| {
                            s.starts_with('*')
                                || ["$*", "@*", "%*", "&*"].iter().any(|p| s.starts_with(p))
                        })
                    {
                        continue;
                    }
                    if !self.env.contains_key_sym(*k) {
                        overlay_keys.push(k.resolve());
                        self.env.insert_sym(*k, v.clone());
                    } else if phaser.dead_keys.contains(k) || !original_env.contains_key_sym(*k) {
                        // Frozen (dead declaring scope), or a key injected by a
                        // prior END phaser's overlay — this phaser's capture is
                        // the authoritative value either way.
                        self.env.insert_sym(*k, v.clone());
                    }
                }
                // Run the body under the package it was declared in: at
                // program exit `current_package` is back to GLOBAL, so an END
                // in a `unit module Foo` would otherwise fail to resolve Foo's
                // own routines by their bare names (Test::Compile's END calls
                // its module-private `delete_compunits`).
                //
                // The declaring *compunit* is restored for the same reason
                // (#7837): the #7797 qualified-name gate asks which compunit
                // is running, and at exit that is the main script — which
                // need never have `use`d the module whose END this is (a
                // module pulled in by `Test.rakumod`'s `use-ok`, i.e. by an
                // `EVAL "use ..."`, is reachable from no exit-time compunit
                // at all), so `Log::Async.instance` inside `Log::Async`'s own
                // END would read as an unknown symbol.
                let saved_package = self.current_package();
                if *package != saved_package {
                    self.set_current_package(package.clone());
                }
                let saved_unit = std::mem::replace(&mut self.current_unit, phaser.unit);
                // The body is the declaring compunit's top-level code: it sees
                // that unit's own `use` imports, not the exit-time main
                // script's.
                self.module
                    .module_loading_unit_stack
                    .push((phaser.unit, self.routine_stack.len()));
                // An `END` declared in a method sees that method's `self`.
                let fixtures_mark = self.routine_stack.fixtures_len();
                if let Some(fixtures) = &phaser.fixtures {
                    self.routine_stack.push_scoped_fixtures(fixtures.clone());
                }
                // An END an `EVAL`'d unit installed calls the routines that
                // unit declared, which left the registry with the unit.
                let unit_routines = self.reinstall_unit_routines(&phaser.unit_routines);
                // An END an `EVAL`'d unit installed reads that unit's own `use`
                // imports, which are no longer open at exit.
                let saved_import_chain = phaser.import_chain.clone().map(|chain| {
                    (
                        self.module.eval_import_chain.replace(chain),
                        self.module.eval_import_unit.replace(phaser.unit),
                    )
                });
                // A closure built in the body records `?FILE` as its compunit
                // (`vm_closure_build`), and at exit `?FILE` is the main
                // script's: `-> uint $t { private-sub }` in a module's END
                // then lost that module's `my sub`s. Scope it to the
                // declaring module, as its mainline load did. An `EVAL` unit
                // (`import_chain`) is not a file, so it keeps the exit one.
                let saved_file = (phaser.import_chain.is_none()
                    && phaser.unit != crate::runtime::main_unit())
                .then(|| {
                    let prev = self.env.get("?FILE").cloned();
                    self.env
                        .insert("?FILE".to_string(), Value::str(phaser.unit.resolve()));
                    prev
                });
                // A phaser is sunk as a statement is.
                let sunk = crate::compiler::sunk_tail::sunk_body(body);
                let body_result = self.run_block(sunk.as_deref().unwrap_or(body));
                if let Some(prev) = saved_file {
                    match prev {
                        Some(f) => {
                            self.env.insert("?FILE".to_string(), f);
                        }
                        None => {
                            self.env.remove("?FILE");
                        }
                    }
                }
                if let Some((chain, unit)) = saved_import_chain {
                    self.module.eval_import_chain = chain;
                    self.module.eval_import_unit = unit;
                }
                if let Some(snapshot) = unit_routines {
                    self.restore_routine_registry(snapshot);
                }
                self.routine_stack.truncate_fixtures(fixtures_mark);
                self.module.module_loading_unit_stack.pop();
                self.current_unit = saved_unit;
                self.set_current_package(saved_package);
                if self.control.halted {
                    // This phaser called `exit`. Whatever status it asked for is
                    // settled now (either it was the first `exit` and owns the
                    // status, or the lock already held it); let the remaining
                    // phasers run instead of inheriting the halt.
                    self.control.exit_status_locked = true;
                    self.control.halted = false;
                }
                if let Err(err) = body_result {
                    if crate::vm::vm_misc_block::is_exceptional_block_exit(&err) {
                        end_errors.push(err);
                    } else {
                        self.io.restore_warn_suppression(warn_mark);
                        return Err(err);
                    }
                }
                // Remove only the overlay keys (captured lexicals not in
                // the current scope), keeping mutations to shared variables.
                for k in &overlay_keys {
                    self.env.remove(k);
                }
            }
            self.io.restore_warn_suppression(warn_mark);
            self.report_end_phaser_errors(&end_errors);
            // Restore the halt for anything downstream that reads it, then drop
            // the status lock: `finish` also runs for a nested in-process
            // program (`is_run`), whose interpreter goes on being used.
            self.control.halted = exit_already_requested || self.control.exit_status_locked;
            self.control.exit_status_locked = saved_exit_lock;
        }
        self.run_pending_instance_destroys()?;
        // Print deprecation report to stderr at program exit
        if let Some(report) = super::deprecation::take_report() {
            let stderr = &mut self.io.output_sink_mut().stderr_output;
            stderr.push_str(&report);
            stderr.push('\n');
            stderr.push_str(super::deprecation::REPORT_REQUEST);
        }
        mainline_leave
    }


}

/// Whether the mainline's final statement yields a fresh rvalue whose value
/// is sunk in sink context (Raku sinks the program's tail expression). Used
/// to decide whether an unhandled Failure produced as the last statement
/// throws.
///
/// Deliberately restricted to **method calls** (`@a.pop`, `Failure.new`,
/// `"x".Int`) and bare **`EVAL`** — the forms whose value is a decontainerized
/// fresh rvalue. Bare *sub* calls (`is $x, $y`, a user `f()`) are excluded:
/// mutsu's soft-Failure modeling of a routine's return diverges from Raku
/// (e.g. `is $failure.WHAT, Failure` yields a Bool in Raku but leaves an
/// unhandled Failure as the statement value here), so tripping them would
/// throw where Raku does not. A bare variable or an assignment keeps the
/// value container-wrapped and never auto-sinks either.
fn tail_stmt_sinks_fresh_rvalue(stmts: &[Stmt]) -> bool {
    // Trailing `SetLine` markers are not statements. A trailing
    // `Stmt::Phaser` is also not the program's real tail statement: a
    // top-level `POST { ... }` is repositioned to the very end of
    // `body_main` regardless of its original textual position (see
    // `run()`'s PRE/POST re-splicing), so it must not shadow the actual
    // last value-producing statement that precedes it.
    crate::ast::last_value_stmt(stmts, crate::ast::TailSkip::MarkersAndPhasers)
        .is_some_and(stmt_tail_is_fresh_rvalue)
}

// ast-walkers: allow -- a spine: follows the last statement only
fn stmt_tail_is_fresh_rvalue(stmt: &Stmt) -> bool {
    match stmt {
        // Bare `EVAL "..."` parses as a `Stmt::Call`; other bare sub calls
        // are excluded (see the doc comment). `chdir` and `indir` are
        // builtins whose Failure result is sunk by a bare statement in
        // Raku, so a failed navigation must report its exception while
        // still remaining a Failure in value position.
        Stmt::Call { name, .. } => {
            matches!(name.as_str(), "EVAL" | "EVALFILE")
        }
        // A `(while ...)` / `(loop ...)` expression tail is a fresh lazy
        // Seq (never a Failure), included so the tail-sink drain above
        // runs its side effects.
        Stmt::While { .. } | Stmt::Loop { .. } => true,
        Stmt::Expr(e) => expr_is_fresh_rvalue(e),
        // A bare block's value is its own last statement's value.
        Stmt::Block(body) | crate::ast::sequence!(body) => {
            tail_stmt_sinks_fresh_rvalue(body)
        }
        Stmt::Given { body, .. } => tail_stmt_sinks_fresh_rvalue(body),
        // The value is that of the branch that ran, whichever it was.
        Stmt::If {
            then_branch,
            else_branch,
            ..
        } => {
            let branches = [then_branch, else_branch];
            branches
                .iter()
                .any(|branch| tail_stmt_sinks_fresh_rvalue(branch))
                && branches.iter().all(|branch| {
                    crate::ast::last_value_stmt(branch, crate::ast::TailSkip::MarkersAndPhasers)
                        .is_none_or(|tail| {
                            stmt_tail_is_fresh_rvalue(tail)
                                || matches!(tail, Stmt::Expr(crate::ast::Expr::Literal(_)))
                        })
                })
        }
        _ => false,
    }
}

// ast-walkers: allow -- a spine: follows the last statement only
fn expr_is_fresh_rvalue(expr: &crate::ast::Expr) -> bool {
    use crate::ast::Expr;
    match expr {
        Expr::Call { name, .. } => matches!(name.as_str(), "chdir" | "indir"),
        Expr::MethodCall { .. }
        | Expr::DynamicMethodCall { .. }
        | Expr::HyperMethodCall { .. } => true,
        // `do { ... }` carries the value of its last statement.
        Expr::DoStmt(inner) => stmt_tail_is_fresh_rvalue(inner),
        Expr::DoBlock { body, .. } => tail_stmt_sinks_fresh_rvalue(body),
        _ => false,
    }
}

/// See the VM-side twin, `Interpreter::should_run_success_queue`
/// (`src/vm/vm_misc_block.rs`), for the KEEP/UNDO rule this implements:
/// the trailing value's definedness, not its truthiness.
fn should_run_success_queue_raw(
    body_result: &Result<(), RuntimeError>,
    current_topic: Option<&Value>,
) -> bool {
    match body_result {
        Ok(()) => crate::runtime::types::value_is_defined(
            &current_topic.cloned().unwrap_or(Value::NIL),
        ),
        Err(e) if !crate::vm::vm_misc_block::is_exceptional_block_exit(e) => {
            crate::runtime::types::value_is_defined(
                &e.return_value.clone().unwrap_or(Value::NIL),
            )
        }
        Err(_) => false,
    }
}
