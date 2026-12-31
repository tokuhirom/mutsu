use super::*;
use crate::runtime::role_concretizations::concretization_owner;
use crate::ast::hash_type_arguments::HashTypeArguments;

/// How deep `type_matches_value_why` may nest in itself (a subset whose base
/// leads back to it, an alias cycle). A legitimate check nests a handful of
/// levels: a subset chain, a parameterization, a coercion.
const MAX_TYPE_CHECK_NESTING: u32 = 256;

thread_local! {
    static TYPE_CHECK_NESTING: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
}

/// One level of `type_matches_value_why` nesting on this thread, released on drop.
struct TypeCheckNesting;

impl TypeCheckNesting {
    // Cost: O(1).
    #[inline]
    fn enter() -> Option<Self> {
        TYPE_CHECK_NESTING.with(|depth| {
            let now = depth.get();
            if now >= MAX_TYPE_CHECK_NESTING {
                return None;
            }
            depth.set(now + 1);
            Some(Self)
        })
    }
}

impl Drop for TypeCheckNesting {
    #[inline]
    fn drop(&mut self) {
        TYPE_CHECK_NESTING.with(|depth| depth.set(depth.get() - 1));
    }
}

/// What the text of a type constraint says about how it can resolve, classified
/// once per symbol ([`Interpreter::constraint_names_itself`]).
mod spelling_shape {
    use crate::symbol::{Symbol, SymbolMemo};

    /// Needs the full resolution: a parameterization, a coercion, an indirect
    /// name, a non-core name with a smiley.
    pub(super) const OTHER: u16 = 0;
    /// A core type's name without a smiley.
    pub(super) const CORE: u16 = 1;
    /// An unqualified name without a smiley that is no core type's.
    pub(super) const SHORT: u16 = 2;
    /// A package-qualified name without a smiley.
    pub(super) const QUALIFIED: u16 = 3;
    /// As `SHORT`, for a built-in constraint the catalogue has no entry for.
    pub(super) const BUILT_IN: u16 = 4;
    /// As `CORE`, with a smiley.
    pub(super) const CORE_SMILEY: u16 = 5;

    // Cost: O(1) on a hit (one atomic load); O(n) once per symbol.
    #[inline]
    pub(super) fn of(spelling: Symbol) -> u16 {
        static SHAPES: SymbolMemo = SymbolMemo::new();
        SHAPES.get(spelling, classify)
    }

    fn classify(text: &str) -> u16 {
        let (base, smiley) = crate::runtime::types::strip_type_smiley(text);
        if base.is_empty() || base.starts_with(':') || base.contains(['(', '[', '{']) {
            return OTHER;
        }
        if !base.contains(':') {
            let built_in = crate::runtime::utils::is_known_type_constraint(base);
            let core =
                built_in && crate::builtin_types::catalog::builtin_type_info(base).is_some();
            return match (smiley.is_some(), core, built_in) {
                (false, true, _) => CORE,
                (true, true, _) => CORE_SMILEY,
                (false, false, true) => BUILT_IN,
                (false, false, false) => SHORT,
                (true, false, _) => OTHER,
            };
        }
        if smiley.is_none() && crate::qualified::is_qualified_str(base) {
            QUALIFIED
        } else {
            OTHER
        }
    }
}

impl Interpreter {
    pub(crate) fn type_arg_value_from_name(&self, name: &str) -> Value {
        // A type object's gist (`(Int)`) names the type; a coercion type's own
        // parentheses (`Int(Any)`) are part of its name.
        let name = name.trim();
        let trimmed = name
            .strip_prefix('(')
            .and_then(|inner| inner.strip_suffix(')'))
            .unwrap_or(name);
        // A value argument recorded by its source spelling (`does R['team']`)
        // is the string it quotes, not a type named `'team'`: compared with
        // the `Str` a constraint `R['team']` evaluates to, the quoted
        // spelling never matched (#21979).
        if let Some(text) = plain_quoted_literal(trimmed) {
            return Value::str_from(text);
        }
        // `R[3]`: no type is named by a number.
        if let Ok(number) = trimmed.parse::<i64>() {
            return Value::int(number);
        }
        if let Some((base, args)) = Self::parse_parametric_type_name(trimmed)
            && self.types.is_role_type_name(&base)
        {
            return Value::parametric_role(
                Symbol::intern(&base),
                args.iter()
                    .map(|arg| self.type_arg_value_from_name(arg))
                    .collect(),
            );
        }
        if let Some(value) = self.spelled_role_argument(name) {
            return value;
        }
        Value::package(Symbol::intern(trimmed))
    }

    /// The value a role's argument spelled `name` stands for where it is no
    /// type: a routine (`R[&code]`), a variable or constant, an enum value, a
    /// `Bool` or a list of such (`R[(1, 2)]`).
    // Cost: O(n), n = bytes of the spelling, plus the lookup of each name in
    // it that is no core type.
    fn spelled_role_argument(&self, name: &str) -> Option<Value> {
        if let Some(value) = self.literal_type_argument(name) {
            return Some(value);
        }
        if let Some(inner) = name.strip_prefix('(').and_then(|rest| rest.strip_suffix(')')) {
            let elements = split_generic_args(inner);
            return (elements.len() > 1).then(|| {
                let of = |element: &&str| self.type_arg_value_from_name(element);
                Value::array(elements.iter().map(of).collect())
            });
        }
        match name {
            "True" => return Some(Value::TRUE),
            "False" => return Some(Value::FALSE),
            _ => {}
        }
        if let Some(routine) = name.strip_prefix('&') {
            return Some(self.resolve_code_var(routine)).filter(|value| !value.is_nil());
        }
        // A scalar is stored under its name without the sigil.
        if let Some(scalar) = name.strip_prefix('$') {
            return self.env().get(scalar).map(Value::deref_container);
        }
        if name.contains(['\u{0}', '[', '(', ' '])
            || crate::runtime::utils::is_known_type_constraint(name)
            || self.has_type_direct(name)
        {
            return None;
        }
        self.constraint_value(name)
    }

    /// The value of a type argument spelled as a number, a word quote or a list
    /// in parentheses (`R[1e3]`, `R[<a b>]`, `R[(a => 1, 2)]`); `None` for any
    /// other spelling.
    // Cost: O(1) for a spelling that starts as none of them, else the parse of
    // the n bytes of `name`.
    fn literal_type_argument(&self, name: &str) -> Option<Value> {
        let starts_number = |text: &str| text.starts_with(|c: char| c.is_ascii_digit());
        let literal = name.starts_with(['<', '\u{ab}', '('])
            || starts_number(name)
            || name.strip_prefix(':').is_some_and(starts_number);
        if !literal {
            return None;
        }
        let (stmts, _) = crate::parse_dispatch::parse_fragment(name).ok()?;
        let argument = stmts.iter().find_map(|stmt| match stmt {
            crate::ast::Stmt::Expr(argument) => Some(argument),
            _ => None,
        })?;
        match argument {
            // `(Int)` is the gist of the type. A statement terminator in
            // `(Int;)` belongs to the grouping, never to the type name.
            Expr::Grouped(inner) if !matches!(inner.as_ref(), Expr::ArrayLiteral(_))
                && !name.contains(';') => None,
            _ => self.value_of_type_argument(argument),
        }
    }

    /// The value of the type argument `argument`, if it is a literal, a type or
    /// a list of such.
    // Cost: O(n), n = size of `argument`, plus the lookup of each name in it.
    // ast-walkers: allow -- evaluates literals; any other term has no value here.
    fn value_of_type_argument(&self, argument: &Expr) -> Option<Value> {
        match argument {
            Expr::Literal(literal) => Some(Value::from(literal.clone())),
            Expr::Grouped(inner) => self.value_of_type_argument(inner),
            Expr::Spelled(spelled) => self.value_of_type_argument(&spelled.expr),
            Expr::ArrayLiteral(elements) if !elements.is_empty() => elements
                .iter()
                .map(|element| self.value_of_type_argument(element))
                .collect::<Option<Vec<Value>>>()
                .map(Value::array),
            Expr::Binary {
                left,
                op: crate::token_kind::TokenKind::FatArrow,
                right,
                ..
            } => match left.as_ref() {
                Expr::Literal(key) => Some(Value::pair(
                    key.as_str()?.to_string(),
                    self.value_of_type_argument(right)?,
                )),
                _ => None,
            },
            Expr::BareWord(name) => Some(self.type_arg_value_from_name(name)),
            Expr::CodeVar(name) => Some(self.type_arg_value_from_name(&format!("&{name}"))),
            _ => None,
        }
    }

    /// Whether the element type `actual` of a container is the type argument
    /// `expected` a class was parameterized with: `Array[Int]` and `Array[Cool]`
    /// are unrelated classes, and so are `Array[Int:D]` and `Array[Int]`.
    // Cost: O(n), n = bytes of the names, plus one subtype walk each way.
    fn type_argument_is(&self, actual: &str, expected: &str) -> bool {
        // Two registered types of one spelling, a lexical one and another
        // (`Array[C]` of an inner `my class C`), are two arguments (#23149).
        let (actual, expected) = (
            actual.strip_prefix("CORE::").unwrap_or(actual),
            expected.strip_prefix("CORE::").unwrap_or(expected),
        );
        if actual != expected
            && ((actual.contains('\u{0}') && self.names_other_registered_type(expected, actual))
                || (expected.contains('\u{0}')
                    && self.names_other_registered_type(actual, expected)))
        {
            return false;
        }
        actual == expected
            || self.parametric_args_same(
                &self.type_arg_value_from_name(actual),
                &self.type_arg_value_from_name(expected),
            )
    }

    /// Whether the element type `actual` conforms to `expected`, the argument
    /// of a role (`Positional[Cool]`), which is covariant.
    // Cost: O(d), d = depth of `actual`'s type hierarchy.
    fn type_argument_conforms(&self, actual: &str, expected: &str) -> bool {
        // A coercion type takes what is of its target or of its source, and is
        // itself of its target's type (#24986).
        if let Some((target, source)) = parse_coercion_type(expected) {
            let actual = parse_coercion_type(actual).map_or(actual, |(target, _)| target);
            return self.type_argument_conforms(actual, target)
                || self.type_argument_conforms(actual, source.unwrap_or("Any"));
        }
        // A pinned name against a plain one, as in `type_argument_is`.
        if actual.starts_with("CORE::") != expected.starts_with("CORE::") {
            let plain = |name: &str| name.strip_prefix("CORE::").unwrap_or(name).to_string();
            return self.type_argument_conforms(&plain(actual), &plain(expected));
        }
        if crate::native_types::is_boxed_for_native(expected, actual) {
            return false;
        }
        Self::type_matches(expected, actual)
            || self.parametric_arg_subtypes(
                &self.type_arg_value_from_name(actual),
                &self.type_arg_value_from_name(expected),
            )
    }

    pub(in crate::runtime) fn normalize_type_capture_value(&self, value: Value) -> Value {
        if let ValueView::Str(name) = value.view()
            && self.is_resolvable_type(&name)
        {
            return self.type_arg_value_from_name(&name);
        }
        value
    }

    /// The type a `constant` type alias names, if `name` is one.
    ///
    /// `constant intptr = uint64;` makes `intptr` usable wherever a type is
    /// expected, so a declared constraint written `CArray[intptr]` has to be
    /// compared against `CArray[uint64]` — the spelling the *value* already
    /// carries, because evaluating `CArray[intptr]` resolves the alias.
    /// (`NativeHelpers`' `MoarVM::Guts::REPRs` picks its word type this way.)
    ///
    /// Only a name currently bound to a plain type object counts, and never one
    /// that is already a type name in its own right, so an ordinary
    /// parameterization such as `CArray[uint64]` is left untouched.
    pub(crate) fn type_alias_target(&self, name: &str) -> Option<String> {
        // A definiteness smiley (`Int:D`, `Str:U`) never names an alias: an
        // alias is declared under a plain identifier, so the env walk below
        // could only miss -- and it ran on every `Int:D` check in a program
        // that loaded a module (#9494). The aliased base with a smiley
        // (`MyInt:D`) is resolved where the smiley is stripped.
        if crate::runtime::types::strip_type_smiley(name).1.is_some() {
            return None;
        }
        if name.is_empty()
            || crate::runtime::utils::is_known_type_constraint(name)
            || self.types.registry().classes.contains_key(name)
            || self.types.registry().roles.contains_key(name)
        {
            return None;
        }
        self.resolve_type_alias_chain(name)
    }

    /// `constraint` with a `constant` alias followed, in the base of a
    /// parameterization (`CA2[uint16]` -> `CArray[uint16]` under `constant CA2 =
    /// CArray`) or as the whole type, smiley kept (`gp:D` -> `Pointer:D` under
    /// `constant \gp = Pointer`). A declaration records its type this way while
    /// the alias is still in scope: the frames that check it later (a submethod
    /// run by the constructor, a CStruct's member layout) do not see the
    /// declaring scope's constants, and rakudo settles the alias when the
    /// attribute compiles (`.type` is the aliased type object).
    ///
    /// `aliases` are the declaring frame's own `(alias, type)` pairs, which win
    /// over the env: the frame's pad is not reachable by name from here.
    // Cost: O(a + c), a = `aliases` + the alias chain's env probes (at most 16),
    // c = length of `constraint`.
    pub(crate) fn resolve_parameterized_alias_base(
        &self,
        constraint: &str,
        aliases: &[(String, String)],
    ) -> String {
        if let Some((target, source)) = crate::type_smiley::split_coercion(constraint) {
            return format!(
                "{}({})",
                self.resolve_parameterized_alias_base(target, aliases),
                self.resolve_parameterized_alias_base(source, aliases)
            );
        }
        if let Some(open) = constraint.find('[')
            && constraint.ends_with(']')
        {
            let base = &constraint[..open];
            let target = aliases
                .iter()
                .find(|(alias, _)| alias == base)
                .map(|(_, target)| target.clone())
                .or_else(|| self.type_alias_target(base));
            if let Some(target) = target {
                return format!("{target}{}", &constraint[open..]);
            }
            return constraint.to_string();
        }
        let (base, smiley) = crate::runtime::types::strip_type_smiley(constraint);
        let target = aliases
            .iter()
            .find(|(alias, _)| alias == base)
            .map(|(_, target)| target.clone())
            // A `my` type hides what an import binds to its name.
            .or_else(|| self.bound_lexical_type_storage(base).map(|own| own.resolve()))
            .or_else(|| self.type_alias_target(base));
        match (target, smiley) {
            (Some(target), Some(smiley)) => format!("{target}{smiley}"),
            (Some(target), None) => target,
            (None, _) => constraint.to_string(),
        }
    }

    pub(crate) fn resolved_type_capture_name(&self, constraint: &str) -> String {
        self.try_resolved_type_capture_name(constraint)
            .unwrap_or_else(|| constraint.to_string())
    }

    /// Whether `constraint` is a plain spelling whose own type is all it can
    /// mean here, so [`Self::try_resolved_type_capture_name_known`] answers
    /// `None` for it: a core type (`Int`, `Bool:D`), or a registered class or
    /// role by its exact name, that no `::T` capture, package alias or lexical
    /// type takes over. What the text alone decides is kept per symbol, so a
    /// repeated check does not read it again. `false` says nothing.
    // Cost: O(1) expected: a symbol lookup, a few atomic loads and hashed
    // probes, and O(n) for the capture filter once any capture was bound.
    #[inline]
    fn constraint_names_itself(&self, constraint: &str, known_direct: bool) -> bool {
        let spelling = crate::qualified::known_symbol(constraint);
        let shape = spelling_shape::of(spelling);
        let compound = matches!(shape, spelling_shape::QUALIFIED | spelling_shape::CORE_SMILEY);
        if shape == spelling_shape::OTHER
            || crate::runtime::types::type_capture_possible(constraint, compound)
        {
            return false;
        }
        if shape == spelling_shape::QUALIFIED {
            return (known_direct || self.has_type_direct(constraint))
                && self.package_type_behind_lexical(constraint).is_none();
        }
        if self.types.package_type_aliases.contains_name(constraint) {
            return false;
        }
        if matches!(shape, spelling_shape::CORE | spelling_shape::CORE_SMILEY) {
            return !self.types.core_type_name_is_imported(constraint);
        }
        if crate::symbol::may_have_lexical_storage(spelling) {
            return false;
        }
        if shape == spelling_shape::BUILT_IN {
            return self.type_of_lexical_package(constraint).is_none();
        }
        known_direct || {
            let registry = self.types.registry();
            registry.classes.contains_key(constraint) || registry.roles.contains_key(constraint)
        }
    }

    /// Core of [`Self::resolved_type_capture_name`], returning `None` instead
    /// of an owned passthrough copy of `constraint` when nothing needs
    /// resolving. `type_matches_value` calls this directly: it runs on every
    /// type check in the interpreter, so the overwhelmingly common case (a
    /// plain constraint like `Any` or `Int` with no capture, generic, or
    /// package alias to resolve) must not pay for a heap allocation just to
    /// immediately compare-and-drop it (#8815 -- adding the package-alias
    /// branch below without this split cost bench-array ~16% of its
    /// instruction count, almost entirely `String` alloc/free churn, even
    /// though the benchmark never uses a package-scoped nested type).
    pub(crate) fn try_resolved_type_capture_name(&self, constraint: &str) -> Option<String> {
        self.try_resolved_type_capture_name_known(constraint, false)
    }

    /// The type `::?CLASS` / `::?ROLE` names in the running frame, for a
    /// `pseudo` (`CLASS:D`) written without the `::?`; a smiley or a coercion
    /// behind it stays.
    // Cost: O(n), n = length of `pseudo`.
    fn enclosing_type_name(&self, pseudo: &str) -> Option<String> {
        let end = pseudo.find([':', '(']).unwrap_or(pseudo.len());
        let sym = match &pseudo[..end] {
            "CLASS" => crate::symbol::wk::class_decl(),
            "ROLE" => crate::symbol::wk::role_decl(),
            _ => return None,
        };
        match self.frame_fixture_value(sym)?.view() {
            ValueView::Package(name) => Some(format!("{}{}", name.as_str(), &pseudo[end..])),
            _ => None,
        }
    }

    /// [`Self::try_resolved_type_capture_name`] for a caller that already
    /// knows whether `has_type_direct(constraint)` holds for its smiley-free
    /// `constraint` (`known_direct`): the type-check memo's admission table
    /// records it per registry generation, and the resolution's final probe
    /// for a package-qualified name is exactly that question.
    // Cost: as `try_resolved_type_capture_name`, less one registry probe of a
    // qualified name when `known_direct`.
    pub(crate) fn try_resolved_type_capture_name_known(
        &self,
        constraint: &str,
        known_direct: bool,
    ) -> Option<String> {
        // A `CORE::`-pinned spelling already names the outer type, and inside
        // the pinned check a registered name must not be re-aliased.
        if constraint.starts_with("CORE::")
            || self.types.core_pin_depth > 0
            || self.types.return_scope_pin_depth > 0
        {
            return None;
        }
        if self.constraint_names_itself(constraint, known_direct) {
            return None;
        }
        if let Some(pseudo) = constraint.strip_prefix("::?") {
            return self.enclosing_type_name(pseudo);
        }
        if let Some(inner) = constraint
            .strip_prefix("::(")
            .and_then(|s| s.strip_suffix(')'))
        {
            // `q<...>` is the common indirect-type spelling in modules: unlike
            // a bare `::T` capture, it names a type from an expression result.
            // Preserve the general form for later evaluation, while resolving
            // literal word quotes without re-entering the VM from this helper.
            if let Some(name) = inner.strip_prefix("q<").and_then(|s| s.strip_suffix('>')) {
                return Some(name.to_string());
            }
        }
        // An object hash's `Value{Key}` (`my T %h{K}`) names two types, one
        // more for each further dimension.
        if constraint.ends_with('}')
            && let Some((value, keys)) = constraint[..constraint.len() - 1].split_once('{')
        {
            let resolved = format!(
                "{}{{{}}}",
                self.resolved_type_capture_name(value),
                keys.split(';')
                    .map(|key| self.resolved_type_capture_name(key.trim()))
                    .collect::<Vec<_>>()
                    .join(";")
            );
            return (resolved != constraint).then_some(resolved);
        }
        // One pass answers every structural question the arms below ask: where
        // the first `:`/`(` smiley-or-coercion suffix starts, where the first
        // `[` parameterization opens, and whether the name is package-qualified.
        // Those were three separate pattern searches over the same few bytes --
        // and `find([':', '('])` is a generic `CharSearcher`, not a `memchr`,
        // so it was the most expensive of the three. Every caller that does
        // reach this function pays the scan once now instead.
        let bytes = constraint.as_bytes();
        let mut suffix_start: Option<usize> = None;
        let mut bracket_start: Option<usize> = None;
        let mut package_qualified = false;
        for (i, &b) in bytes.iter().enumerate() {
            if suffix_start.is_none() && (b == b':' || b == b'(') {
                suffix_start = Some(i);
            }
            if b == b':' && bytes.get(i + 1) == Some(&b':') {
                package_qualified = true;
            }
            if b == b'[' && bracket_start.is_none() {
                bracket_start = Some(i);
            }
        }
        // Both capture arms need a bound `::T` to say anything, so ask the
        // process-global latch once here rather than once inside each
        // `has_type_capture_binding`. `type_matches_value`'s caller-side
        // disjunction (#8815) skips this function outright for a plain
        // constraint, but every other caller -- parameter binding, method
        // dispatch, the typed-store cascade -- arrives here directly.
        if crate::runtime::types::any_type_capture_seen() {
            if self.has_type_capture_binding(constraint)
                && let Some(value) = self.env.get(constraint).map(Value::deref_container)
            {
                // The capture may sit in a shared cell (a `::T` argument passed
                // on by name, `self.next(T)`); its display name is not the
                // type's own name for an anonymous type.
                return Some(match value.view() {
                    ValueView::Package(name) => name.resolve(),
                    ValueView::ParametricRole {
                        base_name,
                        type_args,
                    } => format!(
                        "{}[{}]",
                        base_name.resolve(),
                        type_args
                            .iter()
                            .map(|arg| match arg.view() {
                                ValueView::Package(name) => name.resolve(),
                                _ => arg.to_string_value(),
                            })
                            .collect::<Vec<_>>()
                            .join(",")
                    ),
                    _ => value.to_string_value(),
                });
            }
            // Handle composite type specs where the base name is a type capture
            // but has suffixes like `:D`, `:U`, `()`, `:D()`, etc.
            // E.g., `T:D()` where `T` is a captured type should resolve to `Int:D()`.
            if let Some(suffix_start) = suffix_start
                && let (base, suffix) = (&constraint[..suffix_start], &constraint[suffix_start..])
                && self.has_type_capture_binding(base)
                && let Some(value) = self.env.get(base).map(Value::deref_container)
            {
                let resolved_base = match value.view() {
                    ValueView::Package(name) => name.resolve(),
                    _ => value.to_string_value(),
                };
                return Some(format!("{}{}", resolved_base, suffix));
            }
        }
        // Handle a type capture that appears inside a parameterization's type
        // arguments (`Associative[T]`, `Positional[T]`, `Hash[T,U]`): resolve
        // each captured argument to its bound type so the check becomes e.g.
        // `Associative[Int]`. Without this a genuinely-typed argument
        // (`Hash[Int]`) is checked against the literal, unbound `T` and fails.
        // NOT gated on the capture latch: `type_alias_target` resolves a
        // `constant intptr = uint64` alias with no capture in sight.
        // (A subset minted under that very name -- `Kind[any(A, B)]` -- is a
        // type of its own, not a parameterization whose arguments to
        // re-split at their commas.)
        if let Some(open) = bracket_start
            && constraint.ends_with(']')
            && !self.types.registry().subsets.contains_key(constraint)
        {
            let base = &constraint[..open];
            let inner = &constraint[open + 1..constraint.len() - 1];
            let resolved_args: Vec<String> = inner
                .split(',')
                .map(|arg| {
                    let arg = arg.trim();
                    let resolved = self.resolved_type_capture_name(arg);
                    if resolved != arg {
                        resolved
                    } else {
                        self.type_alias_target(arg)
                            .or_else(|| self.rebound_type_arg_name(arg))
                            .unwrap_or_else(|| arg.to_string())
                    }
                })
                .collect();
            let resolved_inner = resolved_args.join(",");
            // A lexical role (`my role R1[::T]`) is registered under its
            // declaration-site storage name (ADR-0047); `R1[Int]` names it
            // by the source spelling the env binds to that name.
            let resolved_base = if base.contains('\u{0}') {
                base.to_string()
            } else {
                let remapped = self.lexical_env_remap_name(base);
                // `constant CA2 = CArray` makes `CA2[uint16]` mean
                // `CArray[uint16]`, as it does when the expression is
                // evaluated.
                if remapped == base {
                    self.type_alias_target(base).unwrap_or(remapped)
                } else {
                    remapped
                }
            };
            if resolved_inner != inner || resolved_base != base {
                return Some(format!("{}[{}]", resolved_base, resolved_inner));
            }
        }
        // Nested types declared with a compound name are referenced by their
        // leaf inside the declaring package (`Position` for
        // `Data::StaticTable::Position`).  The package alias is the scoped
        // equivalent of the ordinary env alias used by a simple declaration;
        // resolve it before dispatch/binding compares the constraint.
        if !package_qualified && let Some(resolved) = self.package_type_alias(constraint) {
            return Some(resolved);
        }
        // A module's own file-scope `constant` aliases are retained in its
        // package-keyed module scope after loading. Resolve the short spelling
        // there as well as imported package aliases; otherwise a native alias
        // such as `constant time = int64` remains a nominal name and rejects
        // ordinary Int arguments even though Rakudo accepts them.
        if !package_qualified {
            // A lexical type in scope (or captured by the running closure,
            // #18177) is what its spelling names, even where a same-named
            // package type is registered.
            if bracket_start.is_none() && !constraint.contains('(') {
                let (base, smiley) = crate::runtime::types::strip_type_smiley(constraint);
                if let Some(own) = self.package_type_behind_lexical(base) {
                    return Some(pinned_type_name(own, smiley));
                }
                // A core type's spelling (`Bool:D`, `Int`) settles here: the
                // package alias above was its only override, the lexical
                // probe below refuses a catalogued core name, and
                // `type_alias_target` refuses a known type constraint. A
                // `--> Bool:D` return check asked this twice per call, ~670
                // instructions each, to answer `None`.
                if crate::runtime::utils::is_known_type_constraint(base)
                    && crate::builtin_types::catalog::builtin_type_info(base).is_some()
                    && !self.types.core_type_name_is_imported(constraint)
                {
                    return None;
                }
                if let Some(storage) = self.bound_lexical_type_storage(base) {
                    return Some(format!("{}{}", storage.as_str(), smiley.unwrap_or("")));
                }
            }
            // A registered class or role is never an alias target's name
            // (`type_alias_target` refuses it first).
            if known_direct {
                return None;
            }
            return self.type_alias_target(constraint).or_else(|| {
                let (base, smiley) = crate::runtime::types::strip_type_smiley(constraint);
                self.type_of_lexical_package(base)
                    .map(|full| format!("{full}{}", smiley.unwrap_or("")))
            });
        }
        // A compound name relative to the running package: `module Core {
        // role A::Item { method m(A::Item:D $x) } }` registers
        // `Core::A::Item`, and the signature names it `A::Item`
        // (Intl::CLDR's `role CLDR::Item`). Qualify it against the running
        // package chain, keeping any definiteness smiley.
        if bracket_start.is_none() && !constraint.contains('(') {
            let (base, smiley) = crate::runtime::types::strip_type_smiley(constraint);
            // Pinned (#23111): what follows must not read the short name again.
            if let Some(own) = self.package_type_behind_lexical(base) {
                return Some(pinned_type_name(own, smiley));
            }
            // A measured RakuAST name nobody declared is not an alias, a
            // relative compound name or a published head: Raku cannot bind a
            // qualified name with `constant`, and a declaration of the same
            // name is `has_type_direct`. The walk below only ever answered
            // `None` for it, ~10k instructions per check, 267 times per
            // `RakuAST::Deparse` dispatch.
            // `known_direct` speaks for a smiley-free `constraint`, which is
            // then `base` itself.
            let direct = (known_direct && smiley.is_none()) || self.has_type_direct(base);
            if base.starts_with("RakuAST::")
                && crate::rakuast::hierarchy::entry(base).is_some()
                && !direct
            {
                return None;
            }
            if !direct
                && let Some(resolved) = self
                    .resolve_type_alias_chain(base)
                    .or_else(|| self.resolve_relative_compound_type(base).map(str::to_string))
                    .or_else(|| self.published_head_type(base))
            {
                return Some(match smiley {
                    Some(smiley) => format!("{resolved}{smiley}"),
                    None => resolved.to_string(),
                });
            }
        }
        None
    }

    pub(in crate::runtime) fn typed_container_param_expected(
        &self,
        name: &str,
        constraint: &str,
    ) -> Option<String> {
        let constraint = self.resolved_type_capture_name(constraint);
        if name.starts_with('@') {
            Some(crate::type_smiley::name_empty_coercions(format!("Positional[{constraint}]")))
        } else if name.starts_with('%') {
            Some(crate::type_smiley::name_empty_coercions(format!("Associative[{constraint}]")))
        } else {
            None
        }
    }

    /// Whether a container of elements of the type `element` binds to an `@` or
    /// `%` parameter that declares `constraint`.
    // Cost: one type match; two for a coercion type.
    fn element_type_fits(&mut self, constraint: &str, element: &str) -> bool {
        if crate::type_smiley::split_coercion(constraint).is_some() {
            return self.type_argument_conforms(element, constraint);
        }
        // A native type is a parent of no other: `int @x` takes neither an
        // `Array[Int]` nor an `array[int8]`.
        if crate::native_types::is_native_array_element_type(constraint) {
            return element == constraint;
        }
        // The type object of a pinned `CORE::Int` is `Int`: a `my class Int`
        // has its storage name (#25425).
        let element = element.strip_prefix("CORE::").unwrap_or(element);
        self.type_matches_value(constraint, &Value::package(Symbol::intern(element)))
    }

    pub(crate) fn typed_container_param_matches(
        &mut self,
        name: &str,
        constraint: &str,
        value: &Value,
        source_name: Option<&str>,
        source_constraint: Option<&str>,
    ) -> bool {
        // A named argument read out of a hash (`|%h`) arrives in its element.
        let value = value.deref_container();
        let value = value.descalarize();
        let resolved_constraint = self.resolved_type_capture_name(constraint);
        // An object hash declares value and key type together
        // (`my Bool:D %k{Str}` stores the constraint `Bool:D{Str}`), but only
        // the value type takes part in an `Associative[T]` parameter check —
        // the key type is a separate constraint the parameter does not name.
        // Leaving it attached made every object hash fail to bind to a typed
        // `%h` parameter (`Config::TOML`'s `has Bool:D %!key{Array:D}`).
        let source_constraint =
            source_constraint.map(|s| crate::runtime::types::split_object_hash_constraint(s).0);
        if let Some(source_name) = source_name {
            if source_name.starts_with('@') && name.starts_with('%') {
                return false;
            }
            if source_name.starts_with('%') && name.starts_with('@') {
                return false;
            }
        }
        let container_kind_matches = if name.starts_with('@') {
            matches!(value.view(), ValueView::Array(..) | ValueView::Slip(..))
        } else if name.starts_with('%') {
            matches!(value.view(), ValueView::Hash(..) | ValueView::Array(..))
        } else {
            false
        };
        // An `is Array[Int]` instance or type object: its parent's element type
        // decides.
        if let Some(container) = self.typed_container_behind(value) {
            return self.typed_container_param_matches(name, constraint, &container, None, None);
        }
        if container_kind_matches && let Some(source) = source_constraint {
            // Like the metadata path below, compare declared element types with
            // any :D/:U smiley stripped — the smiley constrains the elements'
            // definedness, not the source variable's element TYPE OBJECT
            // (`my Field @f` must satisfy `Field:D @fld`, Text::CSV's
            // `multi method string`).
            let (base, _smiley) = crate::runtime::types::strip_type_smiley(&resolved_constraint);
            return self.element_type_fits(base, source);
        }
        if let Some(metadata) = self.types.container_type_metadata(value)
            && !metadata.value_type.is_empty()
            && container_kind_matches
        {
            // Compare the container's declared VALUE TYPE (a type object)
            // against the constraint with any :D/:U smiley stripped — the
            // smiley constrains the elements' definedness, not the type
            // object (`my Str @u` must satisfy `Str:D :@alpha`).
            let (base, _smiley) = crate::runtime::types::strip_type_smiley(&resolved_constraint);
            return self.element_type_fits(base, &metadata.value_type);
        }

        // A parametric container TYPE OBJECT (`Associative[Str]`,
        // `Array[Int]`, as `Attribute.type` returns for `has Str %.h`)
        // satisfies `Cool %o` / `Cool @o` by its element type, as in Rakudo.
        if let ValueView::Package(pkg) = value.view() {
            let full = pkg.resolve();
            let kind_prefixes: &[&str] = if name.starts_with('@') {
                &["Positional[", "Array["]
            } else if name.starts_with('%') {
                &["Associative[", "Hash["]
            } else {
                &[]
            };
            if let Some(elem) = kind_prefixes
                .iter()
                .find_map(|p| full.strip_prefix(p))
                .and_then(|rest| rest.strip_suffix(']'))
            {
                let (base, _smiley) =
                    crate::runtime::types::strip_type_smiley(&resolved_constraint);
                return self.element_type_fits(base, elem);
            }
        }

        // An object of a class that does `Positional[Int]` is one, however it
        // came to do it.
        if matches!(name.as_bytes().first(), Some(b'@' | b'%')) {
            let role = if name.starts_with('@') { "Positional" } else { "Associative" };
            let (base, _smiley) = crate::runtime::types::strip_type_smiley(&resolved_constraint);
            return self.does_spelled_role(role, base, value) == Some(true);
        }

        // A typed aggregate parameter requires the argument's container type
        // to be declared, not merely inferred from its current elements. An
        // untyped Array/Hash containing only matching values is still an
        // untyped container and must not satisfy Positional[T]/Associative[T].
        false
    }

    /// Resolve a potentially qualified role name to its registered key.
    /// Package-local names are resolved against the current declaration scope
    /// first; the direct and imported aliases below preserve the existing
    /// fallback behavior for fully qualified and external names.
    pub(in crate::runtime) fn resolve_role_key(&self, name: &str) -> Option<String> {
        if let Some(resolved) = self.resolve_type_in_current_package(name)
            && self.types.is_role_type_name(&resolved)
        {
            return Some(resolved);
        }
        if self.types.is_role_type_name(name) {
            return Some(name.to_string());
        }
        // Same topic exclusion as the class-side lookups: see
        // `crate::env::is_magic_sigilless_key`.
        if !crate::env::is_magic_sigilless_key(name)
            && let Some(ValueView::Package(pkg)) = self.env.get(name).map(Value::view)
        {
            let resolved = pkg.resolve();
            if self.types.is_role_type_name(&resolved) {
                return Some(resolved);
            }
        }
        let short = crate::qualified::last_segment(Symbol::intern(name)).as_str();
        if self.types.is_role_type_name(short) {
            return Some(short.to_string());
        }
        None
    }

    /// Compile a subset `where` predicate body to bytecode once and cache it by
    /// subset name. The predicate is fixed for a given subset, so this replaces
    /// the old per-check `eval_block_value` (which recompiled the predicate and
    /// cloned the entire function/proto registry on every type check). Mirrors
    /// `eval_block_value`'s compiler context setup so `$?PACKAGE` /
    /// `$?DISTRIBUTION` / routine-scope naming resolve identically; the first
    /// check's context is frozen into the cache (subset predicates are checked
    /// from a stable package, and Raku closes `where` over the declaration
    /// scope, so this matches or improves on the prior behavior).
    fn compile_subset_predicate(&mut self, name: &str, body: &[Stmt]) -> SubsetPredicateCompiled {
        if let Some(cached) = self.types.subset_predicate_cache.get(name) {
            return cached.clone();
        }
        let mut compiler = crate::compiler::Compiler::new();
        compiler.set_detached_from_scopes();
        // The predicate calls what the `use`s around the check imported (the
        // first check's context is frozen with the rest).
        compiler.seed_lexical_import_chain(self.eval_lexical_import_chain());
        compiler.is_routine = !self.routine_stack.is_empty();
        compiler.lexically_in_routine = !self.routine_stack.is_empty();
        let scope = if let Some(frame) = self.routine_stack.last() {
            compiler.enclosing_package = Some(frame.package.resolve());
            format!("{}::&{}", frame.package, frame.name)
        } else {
            self.current_package()
        };
        compiler.set_current_package(scope);
        compiler.current_distribution = self.module.current_distribution.clone().or_else(|| {
            self.module
                .world.package_distributions.read()
                .get(&self.current_package())
                .cloned()
        });
        let (code, compiled_fns) = compiler.compile(body);
        let compiled = Arc::new((code, compiled_fns));
        self.types
            .subset_predicate_cache
            .insert(name.to_string(), compiled.clone());
        compiled
    }

    /// Materialize the anonymous subset syntax accepted in an object-hash key
    /// constraint (`%.h{subset :: of Str where ...}`). Attribute declarations
    /// carry the key constraint as text, unlike an ordinary `subset` term,
    /// so the normal registry lookup cannot find its predicate. Parse a
    /// private generated declaration once and let the ordinary subset checker
    /// handle base-type coercion, predicate execution, and caching.
    fn resolve_inline_subset_constraint(&mut self, constraint: &str) -> Option<String> {
        let constraint = constraint.trim();
        let rest = constraint.strip_prefix("subset")?.trim_start();
        // The anonymous subset's `::` name marker: syntax, not a package
        // qualifier.
        let rest = rest
            .split_at_checked(2)
            .filter(|(marker, _)| *marker == "::")?
            .1
            .trim_start();
        if rest.is_empty() {
            return None;
        }
        if let Some(name) = self.types.inline_subset_constraints.get(constraint) {
            return Some(name.clone());
        }

        use std::hash::{Hash, Hasher};
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        constraint.hash(&mut hasher);
        let name = format!("__mutsu_anon_hash_key_subset_{:x}", hasher.finish());
        if self.types.registry().subsets.contains_key(&name) {
            self.types
                .inline_subset_constraints
                .insert(constraint.to_string(), name.clone());
            return Some(name);
        }
        let source = format!("subset {name} {rest};");
        let (statements, _) = crate::parser::parse_fragment(&source).ok()?;
        let (base, predicate, version) =
            statements.iter().find_map(|statement| match statement {
                Stmt::SubsetDecl {
                    base,
                    predicate,
                    version,
                    ..
                } => Some((base.clone(), predicate.clone(), version.clone())),
                _ => None,
            })?;
        self.register_subset_decl(
            &name,
            &base,
            predicate.as_ref(),
            None,
            None,
            &version,
            true,
            0,
        );
        self.types
            .inline_subset_constraints
            .insert(constraint.to_string(), name.clone());
        Some(name)
    }

    /// Whether `value` can bind to an untyped `@` parameter: it is
    /// `Positional`, or it composes `PositionalBindFailover` (a `Seq`, which
    /// is cached into a List on bind). Multi dispatch must accept the latter
    /// too -- `(1,2).Seq ~~ Positional` is False, yet `multi f(@a)` takes it.
    // Cost: O(1) amortized, as `type_matches_value`.
    pub(crate) fn binds_to_positional_param(&mut self, value: &Value) -> bool {
        self.type_matches_value("Positional", value)
            || self.type_matches_value("PositionalBindFailover", value)
    }

    /// Whether an argument satisfies a parameter's nominal `constraint` for
    /// dispatch: the type check, plus the failover a `Positional`-typed
    /// parameter grants a Seq (`sub f(Positional $p)`, rakudo#4864). An
    /// exception thrown by a subset's `where` escapes (see
    /// [`Self::type_matches_value_checked`]).
    // Cost: O(1) amortized, as `type_matches_value`.
    pub(crate) fn param_constraint_accepts(
        &mut self,
        constraint: &str,
        value: &Value,
    ) -> Result<bool, RuntimeError> {
        if self.type_matches_value_checked(constraint, value)? {
            return Ok(true);
        }
        // `Positional:D` takes the failover Seq too (a defined one); `:U`
        // never does.
        let (base, smiley) = super::strip_type_smiley(constraint);
        Ok(base == "Positional"
            && smiley != Some(":U")
            && self.type_matches_value("PositionalBindFailover", value))
    }

    // Cost: O(1) when the constraint matches or names no lexical type; the
    // miss path adds one registry-name probe and, on a hit, a scan of the type
    // tables.
    pub(crate) fn type_matches_value(&mut self, constraint: &str, value: &Value) -> bool {
        self.type_matches_value_why(constraint, value, &mut None)
    }

    /// [`Interpreter::type_matches_value`], also reporting why a subset
    /// rejected the value: a `where` predicate that failed by throwing (`fail
    /// "msg"` inside the `where`) leaves its exception in `why`, so a
    /// type-check error can surface that message instead of the generic one.
    // Cost: as `type_matches_value`.
    pub(crate) fn type_matches_value_why(
        &mut self,
        constraint: &str,
        value: &Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        if constraint.ends_with(']')
            && let Some(array) = self.described_array(value)
        {
            return self.type_matches_value_why_for(constraint, None, &array, why);
        }
        self.type_matches_value_why_for(constraint, None, value, why)
    }

    /// [`Self::type_matches_value_why`] for a caller that may already hold
    /// `constraint`'s symbol (`Symbol::intern(constraint)`).
    // Cost: as `type_matches_value`.
    pub(crate) fn type_matches_value_why_for(
        &mut self,
        constraint: &str,
        constraint_sym: Option<Symbol>,
        value: &Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        // `Mu` admits every value -- an instance, a type object, `Nil`, a
        // Junction -- so the answer needs neither the instance memo (whose key
        // costs a scope lookup of the name) nor the full check. Only a class
        // the program itself names `Mu` shadows it.
        if constraint == "Mu" && !self.types.user_declared_classes.contains("Mu") {
            return true;
        }
        // A class configured by `Metamodel::Primitives.configure_type_checking`
        // answers for itself (its cache, or its HOW's `accepts_type`).
        if let Some(answer) = self.configured_class_type_check(constraint, value) {
            return answer;
        }
        // An instance of a user class against `Any` -- the implicit type of
        // every untyped routine parameter, so checked on every such call: a
        // class whose MRO reaches the core `Any` matches it whatever else the
        // name may be bound to (an import alias is consulted only after the
        // core meaning failed), so that fact is answered per class while the
        // registry is unchanged (#12875).
        if constraint == "Any" && self.instance_matches_core_any(value) {
            return true;
        }
        // Inside a pinned check the name means another type than the one the
        // memos below are keyed by.
        if self.types.core_pin_depth > 0 {
            return self.type_matches_value_why_uncached(constraint, value, why);
        }
        // An instance of a user class against a nominal user type: answered
        // per (class, type) while the registry is unchanged (#17331).
        if let Some(key) = self.type_matches_memo_key(value, constraint) {
            return self.memoized_instance_type_check(key, |vm| {
                vm.type_matches_value_why_uncached(constraint, value, why)
            });
        }
        // A plain built-in List/Array/Hash against a nominal type: answered
        // per (container kind, type) while the registry is unchanged.
        if let Some(key) = self.container_matches_memo_key(value, constraint, constraint_sym) {
            return self.memoized_instance_type_check(key, |vm| {
                vm.type_matches_value_why_uncached(constraint, value, why)
            });
        }
        // The type object of a nominal type: per (type, type) likewise.
        if let Some(key) = self.type_object_matches_memo_key(value, constraint, constraint_sym) {
            return self.memoized_instance_type_check(key, |vm| {
                vm.type_matches_value_why_uncached(constraint, value, why)
            });
        }
        self.type_matches_value_why_uncached(constraint, value, why)
    }

    /// [`Self::type_matches_value_why`] without the instance memo.
    // Cost: as `type_matches_value`.
    pub(crate) fn type_matches_value_why_uncached(
        &mut self,
        constraint: &str,
        value: &Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        if self.type_matches_value_why_core(constraint, value, why) {
            return true;
        }
        if self.does_augmented_role(constraint, value) {
            return true;
        }
        // A role's concretization in a class is a type of that class.
        if let Some(class) = concretization_owner(constraint) {
            return self.type_matches_value_why_core(&class, value, why);
        }
        // A declaration object the resolver made (`Declaration::External::
        // Setting`, an instance rather than a node) does the roles rakudo's
        // measured hierarchy gives it (`RakuAST::CompileTimeValue`), when no
        // user class took its name (#16888).
        if constraint.starts_with("RakuAST::")
            && let ValueView::Instance { class_name, .. } = value.view()
            && class_name.as_str().starts_with("RakuAST::Declaration::")
            && !self.types.user_declared_classes.contains(class_name.as_str())
            && crate::rakuast::hierarchy::entry(class_name.as_str()).is_some()
        {
            return crate::rakuast::type_object_does(class_name.as_str(), constraint);
        }
        // A user type imported under a core type's short name (`role Variable`
        // exported by a module) is that name lexically, so a value that is not
        // the core type may still satisfy it through the import alias (#16497,
        // #16579). Tried only after the core meaning failed, so `42 ~~ Any`
        // and friends never reach the alias.
        if self.types.core_pin_depth == 0
            && crate::runtime::utils::is_known_type_constraint(constraint)
            && !constraint.contains(['[', ':'])
            && let Some(bound_val) = self.type_name_binding(constraint)
            && let ValueView::Package(bound) = bound_val.view()
            && bound.as_str() != constraint
            // A lexical type's storage name is its name and a NUL-led mark.
            && crate::qualified::unqualified_part(bound)
                .with_str(|short| short.split('\u{0}').next() == Some(constraint))
            && self.has_type(bound.as_str())
        {
            return self.type_matches_value_why_core(bound.as_str(), value, why);
        }
        false
    }

    /// Whether `value`, a plain value of a core type, does the role
    /// `constraint` through an `augment class Int does R`: what its type object
    /// does. An instance is checked by its class already.
    // Cost: O(1) while no core type is augmented with a role; else as the
    // check of the type object.
    fn does_augmented_role(&mut self, constraint: &str, value: &Value) -> bool {
        if self.types.registry().augmented_with_roles.is_empty()
            || matches!(
                value.view(),
                ValueView::Package(_) | ValueView::Instance { .. } | ValueView::Nil
            )
        {
            return false;
        }
        let base = constraint.split('[').next().unwrap_or(constraint);
        if self.resolve_role_key(base).is_none() {
            return false;
        }
        let name = crate::value::what_type_name(value);
        let name = name.split('[').next().unwrap_or(&name);
        // A type below the augmented one was composed without the role.
        if !self.types.registry().augmented_with_roles.contains(name) {
            return false;
        }
        let type_object = Value::package(Symbol::intern(name));
        self.type_matches_value_why_core(constraint, &type_object, &mut None)
    }

    // Cost: as `type_matches_value`.
    pub(crate) fn type_matches_value_why_core(
        &mut self,
        constraint: &str,
        value: &Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        if (core_scalar_satisfies(constraint, value)
            || (matches!(constraint, "str" | "Str")
                && crate::runtime::box_native::is_null_string("a str", value)))
            && !self.core_name_subset_applies(constraint)
        {
            return true;
        }
        // The check recurses through subset bases, parameterizations and type
        // aliases without crossing a Raku call boundary, so the VM's stack
        // guard never sees a cycle among them. Bound the nesting of the check
        // itself and refuse with a catchable exception instead of aborting the
        // process on a native stack overflow (docs/security.md).
        let Some(_nesting) = TypeCheckNesting::enter() else {
            if why.is_none() {
                *why = Some(Box::new(RuntimeError::new(
                    crate::native_stack::DEEP_RECURSION_MESSAGE,
                )));
            }
            return false;
        };
        // A bare `Uni` against its own core type: decided by the type
        // tables alone (`uni_type_check`), without the resolution walk.
        if self.uni_accepts_by_own_type(constraint, value) {
            return true;
        }
        // An object reblessed on another thread may carry a mixin type this
        // thread has not composed yet (#11456).
        match value.view() {
            ValueView::Instance { class_name, .. } => {
                self.adopt_published_mixin(class_name.as_str());
            }
            // A type object minted on another thread (#17697).
            ValueView::Package(name) => {
                self.adopt_published_minted_type(name.as_str());
            }
            _ => {}
        }
        // A routine does the roles composed into it, through every alias
        // (ADR-11827).
        match Self::composed_current_view(value) {
            Some(current) => self.type_matches_value_unviewed_why(constraint, &current, why),
            None => self.type_matches_value_unviewed_why(constraint, value, why),
        }
    }

    /// [`Self::type_matches_value`] on `value` as given: what a Mixin's own
    /// check uses on its inner value, which must not be re-wrapped in the
    /// routine's composition (ADR-11827).
    // Cost: as `type_matches_value`.
    pub(crate) fn type_matches_value_unviewed(&mut self, constraint: &str, value: &Value) -> bool {
        self.type_matches_value_unviewed_why(constraint, value, &mut None)
    }

    /// Whether `value` satisfies the registered subset `constraint`: its base
    /// type, then its `where` predicate (run with the registry guard dropped,
    /// since it re-enters user code).
    // Cost: O(1) plus the base-type check and the predicate's own cost.
    fn check_registered_subset(
        &mut self,
        constraint: &str,
        subset: &std::sync::Arc<SubsetDef>,
        value: &Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        // The subset's own type object satisfies it, whichever spelling the
        // parameter and the value use (`Pos` and `Cat::Pos` for a `my
        // subset` declared in a class body): checking it by running the
        // `where` against a type object would reject it.
        if let ValueView::Package(name) = value.view() {
            // Lexical-site suffixes (`Cat::Pos\0<id>`) are part of the
            // key, not the name.
            let raw = name.resolve();
            let name = raw.split('\0').next().unwrap_or("");
            let own = constraint.split('\0').next().unwrap_or("");
            let same_subset = |a: &str, b: &str| {
                a == b
                    || crate::qualified::unqualified_part(Symbol::intern(a))
                        == crate::qualified::unqualified_part(Symbol::intern(b))
            };
            if same_subset(name, own)
                && (self.types.registry().subsets.contains_key(raw.as_str())
                    || self.types.registry().subsets.contains_key(name))
            {
                return true;
            }
        }
        if !self.type_matches_value_why(&subset.base, value, why) {
            return false;
        }
        let predicate_value = self.coerce_value_for_constraint(&subset.base, value.clone());
        // A rejection reported by an earlier check (the base's own subset)
        // is superseded by this predicate's verdict.
        *why = None;
        // `where * < 100`: one comparison against a literal, answered
        // without a nested run of the body (`crate::predicate_shape`).
        if subset.predicate_closure.is_none()
            && let Some(cmp) = subset.predicate_int_compare
            && let Some(ok) = self.topic_int_compare_holds(cmp, &predicate_value)
        {
            return ok;
        }
        self.keeping_call_arg_sources(|this| {
            let holds = this.subset_predicate_holds(constraint, subset, value, predicate_value, why);
            if holds {
                this.note_clause_accepted(Some(crate::runtime::ctor_checks::subset_address(subset)), value);
            }
            holds
        })
    }

    /// Run the `where` of `subset`, spelled `constraint`, on `predicate_value`
    /// (`value`, coerced to the base).
    // Cost: O(1) plus the predicate's own body, compiled once.
    fn subset_predicate_holds(
        &mut self,
        constraint: &str,
        subset: &std::sync::Arc<SubsetDef>,
        value: &Value,
        predicate_value: Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        // NOTE: the predicate's env effects must SURVIVE this check —
        // roast S12-subset/subtypes.t counts `$*call1++` side effects in
        // `where` blocks across `~~` checks. Do NOT snapshot/restore the
        // whole env here (a previous attempt broke that test); the
        // per-name saves below cover only the bind variable.
        //
        // Run the predicate as if still lexically inside the package the
        // `subset` was declared in (Raku closes `where` over the
        // declaration scope). Without this, a predicate that references a
        // sibling symbol private to that package (e.g. a `grammar`
        // nested in the same `class` body) resolves it only when the
        // ambient dynamic package happens to already be that class —
        // true inside one of the class's own methods, but NOT while
        // matching a multi candidate's signature during dispatch, before
        // any method body has been entered (#8003).
        let _package_guard = self.enter_package_guarded_sym(subset.decl_package_sym);
        if let Some(closure) = &subset.predicate_closure {
            // Built at the declaration site over its lexicals (#10868).
            self.call_subset_predicate(closure.clone(), predicate_value, why)
        } else if let Some(pred) = &subset.predicate {
            // A predicate that takes its candidate value through a single
            // simple variable is equivalent to running its body with that
            // variable bound — no closure, no `call_sub_value` round-trip.
            // The bind target is `$_` for a bare block `where { $_ %% 2 }`,
            // and the param name for a single-param pointy / Whatever-curry
            // (`where -> $x {...}` and `where * < 1000` both desugar to
            // `Lambda { param }` — `Lambda` only carries a plain name, so it
            // is always an untyped single param; any type/default/trait/
            // sub-signature pointy parses to `AnonSubParams` and falls
            // through below). Running the body inline skips creating a
            // closure (which would flatten/capture the current env) and the
            // extra ping-pong; the closure would have captured the *same*
            // current env, so this is behavior-equivalent. Placeholder blocks
            // (`where { $^a }`) and multi/typed params fall through too.
            // Decided once, at registration (`SubsetDef::predicate_inline`).
            let inline = if subset.predicate_inline {
                super::subset_inline_predicate_shape(pred)
            } else {
                None
            };

            if let Some((body, bind_name)) = inline {
                // Inline execution: compile the block body once (cached by
                // subset name) and run it with the candidate bound to the
                // topic / param variable.
                let compiled = self.compile_subset_predicate(constraint, body);
                let bind_sym = if bind_name == "_" {
                    crate::symbol::wk::topic()
                } else {
                    crate::symbol::Symbol::intern(bind_name)
                };
                let saved = self.env.get_sym(bind_sym).cloned();
                self.env.insert_sym(bind_sym, predicate_value);
                let result = match self
                    .eval_precompiled_block_fast(&compiled.0, &compiled.1)
                    .and_then(|v| self.eval_truthy_result(&v))
                {
                    Ok(truth) => truth,
                    Err(e) => {
                        record_subset_where_fail(why, e);
                        false
                    }
                };
                if let Some(old) = saved {
                    self.env.insert_sym(bind_sym, old);
                } else {
                    self.env.remove_sym(bind_sym);
                }
                result
            } else {
                // The predicate is a fixed `Expr`; compile `[Stmt::Expr(pred)]`
                // once (cached by subset name) and run the cached bytecode on a
                // sub-VM via the lean `eval_precompiled_block_fast` — no
                // per-check recompile and no registry clone (the old
                // `eval_block_value` path did both on every type check).
                let body = [Stmt::Expr(pred.clone())];
                let compiled = self.compile_subset_predicate(constraint, &body);
                // Check if the predicate is a block/lambda (AnonSub, AnonSubParams, etc.)
                // ADR-0033 Phase 1: a Whatever-curried predicate (`where *
                // < 1000`) is still an un-expanded `WhateverCurry` marker
                // at this point, not yet the `Lambda` the fast inline
                // path above matches — it must still be recognized as
                // callable here so it is invoked, not compared as a
                // literal value.
                let is_callable_expr = matches!(
                    pred,
                    Expr::AnonSub { .. }
                        | Expr::AnonSubParams { .. }
                        | Expr::Block(_)
                        | Expr::WhateverCurry(..)
                );
                if is_callable_expr {
                    // Evaluate to get a callable, then call with the value
                    match self.eval_precompiled_block_fast(&compiled.0, &compiled.1) {
                        Ok(callable) if matches!(callable.view(), ValueView::Sub(_)) => {
                            self.call_subset_predicate(callable, predicate_value, why)
                        }
                        Ok(v) => self.eval_truthy(&v),
                        Err(e) => {
                            record_subset_where_fail(why, e);
                            false
                        }
                    }
                } else {
                    // Bare expression: set $_ and evaluate directly
                    let saved = self.env.get("_").cloned();
                    self.env.insert("_".to_string(), predicate_value);
                    let result =
                        match self.eval_precompiled_block_fast(&compiled.0, &compiled.1) {
                            Ok(v) => self.vm_try_smart_match(value, &v),
                            Err(e) => Err(e),
                        };
                    let result = result.unwrap_or_else(|e| {
                        record_subset_where_fail(why, e);
                        false
                    });
                    if let Some(old) = saved {
                        self.env.insert("_".to_string(), old);
                    } else {
                        self.env.remove("_");
                    }
                    result
                }
            }
        } else {
            true
        }
    }

    /// [`Self::type_matches_value_unviewed`], reporting why as
    /// [`Self::type_matches_value_why`] does.
    // Cost: as `type_matches_value`.
    fn type_matches_value_unviewed_why(
        &mut self,
        constraint: &str,
        value: &Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        // A parameterized role's named arguments are no part of the type
        // (#15504).
        //
        // A pun class of a role with named parameters is registered under the
        // spelling that carries them (`R\0default[Any,:c(5)]`, the `::?CLASS`
        // of its methods), so that very spelling is the type, not a
        // parameterization to be trimmed.
        let constraint = if self.types.registry().classes.contains_key(
            crate::runtime::types::strip_type_smiley(constraint).0,
        ) {
            constraint
        } else {
            &*crate::value::constraint_without_named_args(constraint)
        };
        // A type object spelled the same way (an attribute's `NT[Int,
        // :coerce(&cf)]` default) is named without them too.
        if let ValueView::Package(name) = value.view() {
            let spelled = name.as_str();
            if !self.types.registry().classes.contains_key(spelled)
                && let std::borrow::Cow::Owned(plain) =
                    crate::value::constraint_without_named_args(spelled)
            {
                let plain = Value::package(crate::symbol::Symbol::intern(&plain));
                return self.type_matches_value_unviewed_why(constraint, &plain, why);
            }
        }
        // `CORE::v6c::Name` (also `v6d`, `v6e`) is a core type spelled through
        // its revision's package (`use v6.*` code writes
        // `CORE::v6c::PseudoStash:D`): the type is the plain core `Name`.
        // `PseudoStash` is the one class 6.e redefines (6.d has none of its
        // own): a stash or type object matches its own revision's class only.
        for revision in ["CORE::v6c::", "CORE::v6d::", "CORE::v6e::"] {
            if let Some(plain) = constraint.strip_prefix(revision)
                && !plain.starts_with(|c: char| c.is_ascii_lowercase())
            {
                let class = plain.trim_end_matches(":D").trim_end_matches(":U");
                if class == "PseudoStash"
                    && let Some(is_6e) = crate::runtime::methods_call_dispatch::pseudo_stash_revision(value)
                    && is_6e != (revision == "CORE::v6e::")
                {
                    return false;
                }
                return self.type_matches_value_unviewed_why(plain, value, why);
            }
        }
        // `GLOBAL::Name` where a `my class Name` hides the package's type
        // (#23445): the short name is not to be read in this scope again.
        let (spelled, smiley) = crate::runtime::types::strip_type_smiley(constraint);
        if let Some(own) = self.package_type_behind_lexical(spelled) {
            let text = format!("{own}{}", smiley.unwrap_or(""));
            if own.as_str().contains('\u{0}') {
                return self.type_matches_value_unviewed_why(&text, value, why);
            }
            let own = text;
            self.types.core_pin_depth += 1;
            let matched = self.type_matches_value_unviewed_why(&own, value, why);
            self.types.core_pin_depth -= 1;
            return matched;
        }
        // `CORE::Name` names the type the scope outside every `my` declaration
        // of `Name` sees. The parser writes it for a type position that
        // precedes a later `my class Name` in its scope (rakudo resolves a
        // signature's type names where the signature is written).
        if let Some(pinned) = constraint.strip_prefix("CORE::")
            && !pinned.contains(['[', '(', '{', ' '])
            && !crate::qualified::text_segments(
                pinned.trim_end_matches(":D").trim_end_matches(":U"),
            )
            .any(|part| part.contains(':'))
        {
            self.types.core_pin_depth += 1;
            let matched = self.type_matches_value_unviewed_why(pinned, value, why);
            self.types.core_pin_depth -= 1;
            return matched;
        }
        // A subset minted at run time through `SubsetHOW.new_type` is named by
        // free text (`Kind[any(A, B)]`): that name is no parameterization or
        // coercion to be taken apart, only the key of a registered subset.
        if constraint.contains(['[', '(']) {
            let subset = self.types.registry().subsets.get(constraint).cloned();
            if let Some(subset) = subset {
                return self.check_registered_subset(constraint, &subset, value, why);
            }
        }
        // `Cursor` is an alias of `Match` (a grammar instance IS a `Match`),
        // so `has Cursor $.cursor` accepts the grammar `self`.
        let constraint = self.resolve_core_type_alias(constraint);
        // A raw native-element `VMArray` (`BOOTIntArray`, ...) has no
        // `Any` in its MRO, unlike a `BOOTArray` (#12689). Tag probe first:
        // this is the hot path of every parameter bind.
        if value.is_vm_array()
            && constraint == "Any"
            && value.vm_boot_type_name().is_some_and(|n| n != "BOOTArray")
        {
            return false;
        }
        // `type_matches` treats `Any` as universal for a type name, but the
        // type object of a class that inherits from `Mu` only (`class M is
        // Mu`) is not an `Any`: its MRO decides, for `~~` and for an `Any`
        // (or untyped) parameter alike (#18804).
        if constraint == "Any"
            && let ValueView::Package(name) = value.view()
            && self.types.class_type_object_outside_any(name.as_str())
        {
            return false;
        }
        // A core native type object matches a native constraint only by name:
        // `uint8` and `int16` both sit under `Int`, but neither is the other,
        // so `array[uint8] ~~ array[int16]` is False (raku). Without this the
        // value-level rule "an Int binds a native int" fires on the type
        // object's `Int` ancestor.
        if let ValueView::Package(name) = value.view()
            && crate::runtime::native_decl::builtin_native_repr(constraint).is_some()
            && crate::runtime::native_decl::builtin_native_repr(name.as_str()).is_some()
        {
            return name.as_str() == constraint;
        }
        if self.type_matches_value_resolved_why(constraint, value, why) {
            return true;
        }
        if constraint.ends_with(']')
            && let Some(matched) = self.meta_parameterized_match(constraint, value)
        {
            return matched;
        }
        // A short name of a type the running package declares (`Foo` in
        // `unit module M` for `M::Foo`). Its bare binding is in the scope the
        // package was declared in, which a loaded module's routine does not
        // see (ADR-12529): a constraint recorded before the type existed (an
        // `EVAL`'d `class Foo {}; my Foo $x`) still names it.
        if self.types.core_pin_depth == 0
            && !constraint.contains(['\u{0}', ':', '[', '(', '{', ' '])
            && let Some(own) = self.resolve_type_in_current_package(constraint)
            && own != constraint
        {
            return self.type_matches_value_resolved_why(&own, value, why);
        }
        // A lexical type (`my role R` / `my class C`) is stored under
        // `R\u{0}<decl-id>` and only its declaring scope's env maps the
        // source spelling to that name. A multi candidate exported from a
        // module is matched in the CALLER's env, where `R` names nothing, so
        // the spelling is resolved against the registry instead -- but only
        // when exactly one lexical type carries that name, since which of
        // several same-named ones was meant is not recoverable here.
        // A core type's name is that type outside the scope of a lexical one
        // (#24384), and the core type has answered no above.
        if self.types.core_pin_depth > 0
            || crate::ast::core_named_type::is_core_type_name(constraint)
            || constraint.contains(['\u{0}', ':', '[', '(', '{', ' '])
            || !self.types.registry().has_lexical_type_key_for(constraint)
            || self.has_type_direct(constraint)
        {
            return false;
        }
        match self.types.unique_lexical_type_key(constraint) {
            Some(key) => self.type_matches_value_resolved_why(&key, value, why),
            None => false,
        }
    }



    pub(crate) fn type_matches_value_resolved(&mut self, constraint: &str, value: &Value) -> bool {
        self.type_matches_value_resolved_why(constraint, value, &mut None)
    }

    fn type_matches_value_resolved_why(
        &mut self,
        constraint: &str,
        value: &Value,
        why: &mut Option<Box<RuntimeError>>,
    ) -> bool {
        if crate::runtime::attribute_identity::is_bootstrapattr(value) {
            return matches!(constraint, "Mu" | "NQPMu" | "BOOTSTRAPATTR");
        }
        // A nested type declared with a compound name is referenced by its
        // leaf inside the declaring package. Resolve that package-scoped alias
        // before the fast tag checks and subset lookup; assignment/type-check
        // opcodes pass the declaration spelling directly, unlike method
        // dispatch which resolves it while selecting a candidate.
        //
        // Calls the `Option`-returning core directly (not
        // `resolved_type_capture_name`) so the ubiquitous case -- a plain
        // constraint like `Any` or `Int` that needs no resolution at all --
        // skips the `String` allocation this function would otherwise pay on
        // every single type check in the interpreter.
        //
        // The cheap disjunction below mirrors `try_resolved_type_capture_name`'s
        // own early-outs (type-capture bindings, gated by the process-global
        // `any_type_capture_seen`; package aliases, gated by
        // `package_type_aliases` being non-empty; a `[...]` parameterization or
        // a `::(...)` indirect spelling, which its generic-args/`q<...>` branches
        // always inspect regardless of either flag) so a program using neither
        // feature -- the overwhelming majority of type checks -- skips the call
        // (and its internal string scans) entirely instead of re-deriving the
        // same "nothing to do" verdict on every invocation.
        if (constraint.starts_with("::(")
            || constraint.contains('[')
            || crate::runtime::types::any_type_capture_seen()
            || !self.types.package_type_aliases.is_empty()
            || !self.module.world.module_scope_lexicals.read().is_empty())
            && let Some(resolved_constraint) = self.try_resolved_type_capture_name(constraint)
        {
            return self.type_matches_value_why(&resolved_constraint, value, why);
        }
        // An imported parameterized role written bare (`Box[P]` for the
        // exporter's `ParamRoleExporter::Box`) is checked under its package
        // alias. Only the check takes it: a declaration's type object is
        // built from the spelling. The spelling itself is still tried below:
        // some core-shaped types (`CArray[uint8]`) match by it.
        if constraint.contains('[')
            && let Some(aliased) = self.parameterized_package_alias(constraint)
            && self.type_matches_value_why(&aliased, value, &mut None)
        {
            return true;
        }
        // Hot-path fast accept (ADR-0004 J3): a concrete value whose exact tag /
        // class matches the bare constraint name. Sound unless a user `subset`
        // shadows the name (then the full checker below must run its predicate),
        // so it is gated on the subset registry. This skips the long string-
        // compare gauntlet for the ubiquitous `Int $n` / `Point $p` params.
        //
        // A `WrapVarRef` bind source (`my Str $chunk := @ch[$i]`, the element
        // usually already promoted to a shared cell) is accepted by the plain
        // value it carries, which is what the general checker below ends up
        // testing for it too; only the accept is taken early.
        let carried;
        let value_for_tag = if value.is_varref() {
            let inner = value.unwrap_varref();
            carried = if matches!(
                inner.view(),
                ValueView::ContainerRef(_) | ValueView::ContainerView(_)
            ) {
                inner.deref_container()
            } else {
                inner.clone()
            };
            if !carried.is_lazy_match_value()
                && matches!(
                    carried.view(),
                    ValueView::Int(_)
                        | ValueView::Num(_)
                        | ValueView::Str(_)
                        | ValueView::Bool(_)
                        | ValueView::Instance { .. }
                )
            {
                &carried
            } else {
                value
            }
        } else {
            value
        };
        let tag_match = if value_for_tag.is_lazy_match_value() {
            // A lazy Match answers the ubiquitous constraints without
            // materializing. `Match` holds for a grammar cursor too (raku:
            // `Grammar` IS a `Match` subclass), as does the cursor's own class.
            // Unlisted constraints (subsets, roles) fall through to the full
            // checker below, which materializes through `view()` as an Instance.
            matches!(constraint, "Match" | "NQPMatchRole" | "Any" | "Mu")
                || constraint == value_for_tag.match_dispatch_class()
        } else {
            // The lowercase native aliases are accepted alongside the boxed
            // names exactly as the general checker below does for them (an
            // `int` constraint admits any Int; see `type_matches`): the
            // vendored `Test.rakumod` counts its tests in `my int` lexicals,
            // so every assertion paid the full gauntlet for `int` twice.
            match value_for_tag.view() {
                // Sized native int constraints (`uint32`, `int8`, `atomicint`,
                // ...) match an Int/Bool value exactly as `type_matches`'s
                // general checker does at its `is_native_int_type` arm --
                // hoisted here so a `sub rotl(uint32 $n, ...)`-shaped hot loop
                // (every RIPEMD round binds one) does not pay the ~15-comparison
                // gauntlet in front of that arm on every call.
                ValueView::Int(_) => {
                    constraint == "Int"
                        || constraint == "int"
                        || crate::runtime::native_types::is_native_int_type(constraint)
                }
                // A value of an `Int`-based enum (`Order::More`, what `cmp`
                // returns) is an `Int`, so a native int constraint admits it
                // as it admits the number (`my int $c = $a cmp $b`); the
                // general checker reaches that only through its role-key and
                // MRO walk (~7k instructions per assignment).
                ValueView::Enum {
                    value: crate::value::EnumValue::Int(_),
                    enum_type,
                    ..
                } => {
                    enum_type.as_str() == constraint
                        || constraint == "int"
                        || crate::runtime::native_types::is_native_int_type(constraint)
                }
                // An enum value is of its own enum type: `PvtMode :$private`
                // given `pvmAuto` (AttrX::Mooish's `invoke-opt`) otherwise
                // walked the whole gauntlet to accept it (#17335).
                ValueView::Enum { enum_type, .. } => enum_type.as_str() == constraint,
                ValueView::BigInt(_) => constraint == "Int",
                ValueView::Num(_) => constraint == "Num" || constraint == "num",
                // A `Rat $r` parameter otherwise walked the whole gauntlet
                // below, through the role-key resolution, to accept its own
                // type (~1.4k instructions per bind). `value_type_name`
                // tells a FatRat-flavoured BigRat from a Rat-flavoured one.
                ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..)
                | ValueView::Complex(..) => {
                    constraint == crate::runtime::value_type_name(value_for_tag)
                }
                ValueView::Str(_) => constraint == "Str" || constraint == "str",
                ValueView::Bool(_) => {
                    constraint == "Bool"
                        || crate::runtime::native_types::is_native_int_type(constraint)
                }
                ValueView::Instance { class_name, .. } => class_name.as_str() == constraint,
                // Every normalization form is a `Uni` (`NFC`, `NFD`, `NFKC`
                // and `NFKD` all derive from it), and `unjsonify-string`'s
                // `Uni:D \codes` binds one per escaped JSON string.
                ValueView::Uni(_) => {
                    constraint == "Uni"
                        || constraint == crate::runtime::value_type_name(value_for_tag)
                }
                // `LazyList` can present as `Array`, `List`, or `Seq` depending
                // on context markers (`.List`/`.Array`/`.cache`) and whether it
                // is a CatHandle puller or a `gather` pipe. `value_type_name` is
                // the single authoritative oracle for this (ADR-0038 S2); defer
                // to it here instead of re-deriving a partial answer, so this
                // fast-accept never disagrees with the general checker below.
                ValueView::LazyList(_) => {
                    constraint == crate::runtime::value_type_name(value_for_tag)
                }
                ValueView::Array(_, kind) if kind.is_itemized() => constraint == "Scalar",
                _ => false,
            }
        };
        if tag_match && !self.types.is_subset_type_name(constraint) {
            return true;
        }
        // An `IterationBuffer` is an `Any` with no collection role: rakudo
        // rejects one for an `@` parameter.
        if matches!(constraint, "Positional" | "PositionalBindFailover" | "Iterable" | "List" | "Array")
            && value.is_iteration_buffer_view()
        {
            return false;
        }
        // A plain `Int`/`Num`/`Str`/`Rat` value against a different one of those
        // core classes is a miss, and the general checker below reaches it only
        // after its whole gauntlet (~6k instructions): the common outcome of
        // every non-matching candidate of a multi (#12942).
        if core_scalar_classes_are_disjoint(value_for_tag, constraint)
            && !self.types.is_subset_type_name(constraint)
        {
            return false;
        }
        // A plain `Int`/`Num`/`Str`/`Rat` value is none of the collection roles
        // (`Int ~~ Iterable`, `Str ~~ Positional`, `Num ~~ Associative` are all
        // False in raku), and the general checker reaches that only after its
        // whole role-key / MRO gauntlet (~9k instructions per miss: the
        // `nqp::istype($pos, Iterable)` a `CArray` read runs on every index).
        // Sound unless the program gave that class a role (`augment class Int
        // does Iterable`, `Int.^add_role`): those record the composition, and
        // `only_core_roles_composed` refuses any composition it cannot place.
        //
        // Cost: O(1).
        if matches!(constraint, "Iterable" | "Positional" | "Associative")
            && let Some(own) = match value_for_tag.view() {
                ValueView::Int(_) | ValueView::BigInt(_) => Some("Int"),
                ValueView::Num(_) => Some("Num"),
                ValueView::Str(_) => Some("Str"),
                ValueView::Rat(..) => Some("Rat"),
                _ => None,
            }
            && !self.types.is_subset_type_name(constraint)
            && self.types.only_core_roles_composed(own, constraint)
        {
            return false;
        }
        // `Mu` is the root of the type hierarchy: every value, container, type
        // object, junction and failure is a `Mu`. The general checker below
        // reaches the same answer only at the end of its walk, and a `Mu`
        // parameter is the shape every assertion routine in `Test.rakumod`
        // declares (`ok(Mu $cond, ...)`, `proclaim(Bool(Mu) $cond, ...)`).
        if constraint == "Mu" && !self.types.is_subset_type_name("Mu") {
            return true;
        }
        // `Any` is the next root down, and a concrete native scalar is an
        // `Any` by construction (`Int`/`Num`/`Str`/`Bool`/`Rat` all derive
        // from `Cool`). This is the implicit constraint the binder checks on
        // every untyped `$` parameter -- to reject a Junction, which is a Mu
        // but not an Any -- so without the fast accept every such argument
        // walked the whole gauntlet below (the MRO dispatch, the role-key
        // resolution, the parametric/coercion parsers) to reach the answer
        // `Any` has for it. Gated on the subset registry like the tag accept
        // above; a type object, an instance of a class that `is Mu`, a
        // junction, a container, or anything else keeps the full checker.
        if constraint == "Any"
            && matches!(
                value.view(),
                ValueView::Int(_)
                    | ValueView::Num(_)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
                    | ValueView::BigInt(_)
                    | ValueView::Rat(..)
            )
            && !self.types.is_subset_type_name("Any")
        {
            return true;
        }
        if let ValueView::Scalar(inner) = value.view() {
            return self.type_matches_value_why(constraint, inner, why);
        }
        // A `ContainerRef`/`ContainerView` (a `:=`-bound or aliased element —
        // e.g. an array slot or hash entry holding a shared cell) is checked
        // against the type of the value it holds, not the cell itself: without
        // this, `array_elements_match_constraint`'s element-level fallback
        // (which does not itself deref) saw the cell's opaque shape and fell
        // through to "no match", misreporting a perfectly type-conforming
        // element as `Any` (`my SomeRole @x = @a.values` on an `@a` whose
        // elements are container cells).
        // A `.VAR` view is the `Scalar` container itself, which is what its
        // `.^name` reports: `$x.VAR ~~ Scalar` (#18349).
        if constraint == "Scalar" && matches!(value.view(), ValueView::ContainerView(_)) {
            return true;
        }
        if matches!(
            value.view(),
            ValueView::ContainerRef(_) | ValueView::ContainerView(_)
        ) {
            let inner = value.deref_container();
            return self.type_matches_value_why(constraint, &inner, why);
        }
        // `PositionalBindFailover` is the implicit check `binding_signature.rs`
        // runs on every parameter bind, not just `@`-sigil ones (the flag is
        // computed before the sigil is looked at), to decide whether a
        // non-Positional `@` argument needs coercing first. Only `Seq`/
        // `HyperSeq`/`RaceSeq` and a user class that explicitly composes the
        // role can ever satisfy it (`builtin_types/catalog.rs`); none of
        // these plain value shapes can, by construction, so this rejects
        // them in one match instead of walking the ~30-branch string
        // gauntlet in `type_matches` down to the final `dispatch_mro`
        // fallback, which always answered `false` for them anyway. A
        // RIPEMD-shaped hot loop (`-> blob32 $h, @words { ... }`) runs this
        // check on every round for both its `@`- and `$`-sigil parameters.
        if constraint == "PositionalBindFailover"
            && matches!(
                value.view(),
                ValueView::Int(_)
                    | ValueView::Num(_)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
                    | ValueView::BigInt(_)
                    | ValueView::Rat(..)
                    | ValueView::FatRat(..)
                    | ValueView::Complex(..)
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. }
                    | ValueView::Array(..)
                    | ValueView::Hash(..)
                    | ValueView::Set(..)
                    | ValueView::Bag(..)
                    | ValueView::Mix(..)
                    | ValueView::Pair(..)
                    | ValueView::ValuePair(..)
            )
        {
            return false;
        }
        if constraint.trim_start().starts_with("subset ::")
            && let Some(resolved) = self.resolve_inline_subset_constraint(constraint)
        {
            return self.type_matches_value_why(&resolved, value, why);
        }
        // A grammar's Match is typed by the grammar itself, so a grammar
        // declared under `X::` (`Crane` has one inside
        // `class X::Crane::PathOutOfRange`) would otherwise satisfy the
        // name-based `Exception` subtyping rule in `type_matches` and make
        // `$/ ~~ Exception` True. See `Value::instance_is_exception_by_name`.
        if constraint == "Exception" && value.is_match_instance() {
            return false;
        }
        // Every enum value and every enum type object does `Enumeration`: those
        // are their own `Value` shapes, so no composed-role list mentions the
        // role and the membership has to be asserted here. Anything else FALLS
        // THROUGH to the ordinary role check rather than being denied — an
        // ordinary class may compose `Enumeration` too (the role is supplied by
        // `ENUMERATION_ROLE_PRELUDE`, as `raku-doc`'s own `class DNA does
        // Enumeration` example and `Logic::Ternary` both do), and denying it
        // here made `$instance ~~ Enumeration` `False` for a class that had
        // just composed the role.
        if self.types.enum_does_marker_role(value, constraint) {
            return true;
        }
        if constraint == "Enumeration" {
            match value.view() {
                ValueView::Enum { .. } => return true,
                ValueView::Package(name)
                    if self.types.registry().enum_types.contains_key(name.as_str()) =>
                {
                    return true;
                }
                _ => {}
            }
        }
        // The native socket classes (`IO::Socket::INET`, `IO::Socket::Async`)
        // do the built-in `IO::Socket` role in Raku, but mutsu implements them
        // natively rather than by composing a `RoleDef`, so the role membership
        // must be asserted here. This lets a user class that composes
        // `IO::Socket` (e.g. the community `IO::Socket::SSL` binding, whose
        // `set-socket(IO::Socket $s)` receives a plain INET socket) accept them.
        if constraint == "IO::Socket"
            && let ValueView::Instance { class_name, .. } = value.view()
            && crate::sym_in!(class_name, "IO::Socket::INET" | "IO::Socket::Async")
        {
            return true;
        }
        // The INET type object does it too (`IO::Socket::INET ~~ IO::Socket`,
        // a `IO::Socket ::T = IO::Socket::INET` role parameter default,
        // #21781). `IO::Socket::Async` is no `IO::Socket` in rakudo.
        if constraint == "IO::Socket"
            && let ValueView::Package(class_name) = value.view()
            && class_name == crate::sym!("IO::Socket::INET")
        {
            return true;
        }
        if constraint == "Inf" {
            return matches!(value.view(), ValueView::Num(n) if n.is_infinite() && n.is_sign_positive());
        }
        if constraint == "NaN" {
            return matches!(value.view(), ValueView::Num(n) if n.is_nan());
        }
        if constraint == "Nil" {
            // A `Nil` parameter/constraint accepts only Nil itself (and
            // Failure, which is a Nil subclass) — NOT arbitrary undefined
            // values. Needed so `multi method m(Nil)` out-narrows a coercion
            // candidate like `m(Str() $s)` for a literal Nil argument.
            return value.is_nil_object()
                || crate::value::failure_class::is_failure_value(value)
                || matches!(value.view(), ValueView::Package(name) if name == crate::sym!("Nil"));
        }
        // The type object of an `Int`-based enum is an `Int` type
        // (`E ~~ Int`); the candidate ranking puts it one step below `Int`
        // (#13243).
        if constraint == "Int"
            && let ValueView::Package(name) = value.view()
            && self.is_int_enum_type_name(name.as_str())
        {
            return true;
        }
        // A subset this unit declared under the core name (`subset UInt of
        // Int where * > 5`) decides by its own `where` (#21450).
        if constraint == "UInt" && !self.core_name_subset_applies(constraint) {
            return match value.view() {
                ValueView::Int(i) => i >= 0,
                ValueView::BigInt(n) => n.sign() != num_bigint::Sign::Minus,
                // Bool is Int-based in Raku (`False` is 0 and `True` is 1),
                // so both values satisfy UInt's non-negative subset predicate.
                ValueView::Bool(_) => true,
                ValueView::Package(name) => {
                    let name = name.resolve();
                    // A user subset of `UInt` (`subset P of UInt where ...`) is one.
                    name == "UInt"
                        || name == "Int"
                        || self.types.resolve_subset_base_type(&name) == "UInt"
                        // Any other `Int` type object (`Bool`, `IntStr`, a user
                        // `Int` subclass) is not `.DEFINITE`, so it passes.
                        || self.type_matches_value_resolved("Int", value)
                        // The type object of an `Int`-based enum (`enum E <a b>`).
                        || self.is_int_enum_type_name(name.as_str())
                }
                ValueView::Enum {
                    value: crate::value::EnumValue::Int(i),
                    ..
                } => *i >= 0,
                // `$n but Role` is still the number it wraps.
                ValueView::Mixin(inner, _) => {
                    let inner = inner.as_ref().clone();
                    self.type_matches_value_resolved("UInt", &inner)
                }
                // An instance of a user `Int` subclass is the number it wraps.
                ValueView::Instance { .. } => {
                    match crate::value::numeric_payload::numeric_subclass_payload(value) {
                        Some(payload) if self.type_matches_value_resolved("Int", value) => {
                            self.type_matches_value_resolved("UInt", &payload)
                        }
                        _ => false,
                    }
                }
                _ => false,
            };
        }
        if let Some((base, _)) = constraint.split_once(':')
            && base == "Variable"
            && varref_from_value(value).is_some()
        {
            return true;
        }
        if constraint == "Variable" && varref_from_value(value).is_some() {
            return true;
        }
        if let ValueView::Enum { enum_type, value: enum_value, .. } = value.view() {
            let enum_name = enum_type.resolve();
            if constraint == enum_name || Self::type_matches(constraint, &enum_name) {
                return true;
            }
            // `my Array enum E (:a[1, 2])`: a value of an enum with a non-Int/Str
            // base type is also an instance of that base type.
            if let crate::value::EnumValue::Generic(inner) = enum_value
                && self.type_matches_value(constraint, inner)
            {
                return true;
            }
            // A package-scoped enum lives under its qualified key (`Foo::E`)
            // while the constraint spells the short name the source wrote.
            if self.types.core_pin_depth == 0
                && self
                    .resolve_enum_type_key(constraint)
                    .is_some_and(|key| key.as_str() == &*enum_name)
            {
                return true;
            }
            // An `enum Flags does Weird (...)` value does the composed role, the
            // same way an instance of a class that composes it does.
            let constraint_base = constraint.split('[').next().unwrap_or(constraint);
            if self
                .types.registry()
                .class_composed_roles
                .get(&enum_name)
                .is_some_and(|roles| {
                    roles.iter().any(|role| {
                        role == constraint
                            || role.split('[').next().unwrap_or(role) == constraint_base
                    })
                })
            {
                return true;
            }
        }
        // The type object of a package-scoped enum (`Foo::E`) against the
        // short spelling the constraint wrote (`E`).
        if let ValueView::Package(package_name) = value.view()
            && self.types.core_pin_depth == 0
            && self.types.registry().enum_types.contains_key(package_name.as_str())
            && self
                .resolve_enum_type_key(constraint)
                .is_some_and(|key| key.as_str() == package_name.as_str())
        {
            return true;
        }
        // An enum type is an `Int` or a `Str` subtype, `Cool` included.
        if let ValueView::Package(package_name) = value.view()
            && self
                .enum_base_type_mro(package_name.as_str())
                .is_some_and(|mro| mro.contains(&constraint))
        {
            return true;
        }
        let package_matches_type = |package_name: &str, type_name: &str| -> bool {
            let package_base = package_name.split('[').next().unwrap_or(package_name);
            let (package_base, _) = strip_type_smiley(package_base);
            if Self::type_matches(type_name, package_base) {
                return true;
            }
            if let Some(class_def) = self.types.registry().classes.get(package_base) {
                return class_def
                    .parents
                    .clone()
                    .iter()
                    .any(|parent| Self::type_matches(type_name, parent));
            }
            false
        };
        if let ValueView::Package(package_name) = value.view()
            && let Some((lhs_base, lhs_inner)) =
                crate::runtime::types::parse_generic_constraint(package_name.as_str())
            && let Some((rhs_base, rhs_inner)) = crate::runtime::types::parse_generic_constraint(constraint)
            && Self::type_matches(rhs_base, lhs_base)
        {
            return self.type_argument_names_conform(
                rhs_base,
                &split_generic_args(lhs_inner),
                &split_generic_args(rhs_inner),
            );
        }
        if let ValueView::Package(package_name) = value.view()
            && let Some((target, _)) = parse_coercion_type(package_name.as_str())
        {
            // A coercion type is its target: `Str(Int)` is a `Str`, and no
            // `Int` for the source it accepts.
            return self.type_matches_value(constraint, &Value::package(Symbol::intern(target)));
        }
        if let ValueView::Package(package_name) = value.view()
            && let Some((target, source)) = parse_coercion_type(constraint)
        {
            let pkg_resolved = package_name.resolve();
            let target_ok = package_matches_type(&pkg_resolved, target);
            // A bare `T()` coerces from `Any`, so an `Any` type object (or any
            // other type object below `Any`) is accepted and handed to the
            // coercion, as rakudo does (`my PDF::COS::Null() $n = Any` calls
            // `COERCE(Any:U)`).
            let source_ok = self.type_matches_value(source.unwrap_or("Any"), value);
            return target_ok || source_ok;
        }
        // Raku's `Metamodel::TypePretense`: an un-composed role type object
        // "pretends" to be part of the `Cool`/`Any`/`Mu` chain, so
        // `role R {}; R ~~ Cool` is True even though a role has no MRO of its
        // own. `Any`/`Mu` already answer True through the universal arms in
        // `type_matches`; `Cool` is the level that needs asserting here.
        // Only the role type OBJECT pretends — an instance of a class that
        // composes the role is judged by that class's own MRO.
        if constraint == "Cool" {
            let role_type_name = match value.view() {
                ValueView::Package(package_name) => Some(package_name.resolve()),
                // A curried role (`R[Int]`) is a role type object too.
                ValueView::ParametricRole { base_name, .. } => Some(base_name.resolve()),
                _ => None,
            };
            if let Some(name) = role_type_name {
                let base = name.split_once('[').map_or(name.as_str(), |(base, _)| base);
                if self.types.is_role_type_name(base) {
                    return true;
                }
            }
        }
        if let ValueView::Package(package_name) = value.view()
            && package_matches_type(package_name.as_str(), constraint)
        {
            return true;
        }
        // Handle coercion types: Int() matches anything, Int(Rat) matches Rat
        if let Some((target, source)) = parse_coercion_type(constraint) {
            return if let Some(src) = source {
                self.type_matches_value(src, value) || self.type_matches_value(target, value)
            } else {
                true
            };
        }
        // A *bare* `array` constraint accepts any native `array[T]` value: the
        // parameterization only narrows, and `NativeHelpers::Blob`'s
        // `pointer-to` overload spells its native-array candidate exactly this
        // way (`(array:D \arr, $typed)`). A plain (non-native) `Array` must
        // keep answering `False` here — raku parity, since `array` and `Array`
        // are distinct types (see `todo/deep/nativehelpers-blob-moarvm-guts.md`
        // Gap C) — so this only matches when container metadata confirms a
        // native-typed array; it never falls back to a bare `ValueView::Array`
        // check the way the parameterized "array" arm below does not either.
        if constraint == "array"
            && matches!(value.view(), ValueView::Array(..))
            && self.types.container_type_metadata(value).is_some_and(|m| {
                m.declared_type
                    .as_deref()
                    .is_some_and(|d| d == "array" || d.starts_with("array["))
            })
        {
            return true;
        }
        // Raku parity, the mirror of the arm above: `array` and `Array` are
        // *distinct* types (`array`'s MRO is `array, Cool, Any, Mu` — it does
        // `Positional`/`Iterable`/`Cool`, but it is not an `Array`), so a
        // native `array[T]` must answer False to an `Array` constraint even
        // though mutsu represents it as the `Array` variant of `Value`. Only the `Array`
        // name is narrowed here; `Positional`, `Iterable`, `Cool` and `Any`
        // keep matching through the generic tail exactly as raku reports them.
        // The same holds for `List`: `array`'s MRO has no `List` in it, so
        // `(List:D $a)` must not claim a native array that `(array:D $a)`
        // would take (PDF::Grammar::Test's `json-eqv` candidates).
        if (constraint == "Array" || constraint.starts_with("Array[") || constraint == "List")
            && matches!(value.view(), ValueView::Array(..))
            && self.types.container_type_metadata(value).is_some_and(|m| {
                m.declared_type
                    .as_deref()
                    .is_some_and(|d| d == "array" || d.starts_with("array["))
            })
        {
            return false;
        }
        if let Some((base, inner)) = crate::runtime::types::parse_generic_constraint(constraint) {
            if matches!(base, "Array" | "Positional" | "Hash" | "Associative")
                && !(matches!(base, "Array" | "Hash") && self.is_parameterized_user_container(value))
                && let Some(container) = self.typed_container_behind(value)
                && self.type_matches_value(constraint, &container)
            {
                return true;
            }
            // `my Str @a is Array[Int]` is an `Array[Int][Str]`, whose parent
            // is `Array[Int]`.
            if matches!(base, "Array" | "Hash")
                && let Some(declared) = self
                    .types
                    .container_type_metadata(value)
                    .and_then(|info| info.declared_type)
                && let Some((parent, _)) = crate::ast::keyed_hash::split_last_arguments(&declared)
                && parent.ends_with(']')
            {
                let wanted = crate::ast::keyed_hash::canonical_name(constraint);
                return wanted == parent || wanted == declared;
            }
            match base {
                "array" => {
                    if let ValueView::Array(..) = value.view()
                        && let Some(metadata) = self.types.container_type_metadata(value)
                        && metadata
                            .declared_type
                            .as_deref()
                            .is_some_and(|declared| declared.starts_with("array["))
                    {
                        return self.type_matches_value(
                            inner,
                            &Value::package(Symbol::intern(&metadata.value_type)),
                        );
                    }
                    return false;
                }
                "Array" | "List" | "Positional" => {
                    if let ValueView::Array(items, ..) = value.view() {
                        // Prefer the container's declared element type when known
                        // (typed arrays carry metadata); otherwise fall back to a
                        // value-based check (an empty array matches vacuously).
                        let (inner_base, _) = strip_type_smiley(inner);
                        if let Some(metadata) = self.types.container_type_metadata(value)
                            && !metadata.value_type.is_empty()
                        {
                            if base != "Positional" {
                                return self.type_argument_is(&metadata.value_type, inner);
                            }
                            let (mvt_base, _) = strip_type_smiley(&metadata.value_type);
                            return inner_base == "Mu"
                                || inner_base == "Any"
                                || self.type_argument_conforms(mvt_base, inner_base);
                        }
                        // An untyped Array/List is a distinct type from
                        // `Array[Int]`, however well its elements fit (#15336).
                        let _ = items;
                        return false;
                    }
                    // `Positional[Int]` / `Associative[Int]` are builtin roles:
                    // their type object is a `ParametricRole`, compared with the
                    // constraint by the role-argument check further down.
                    if !matches!(value.view(), ValueView::ParametricRole { .. }) {
                        return matches!(base, "Positional" | "Associative")
                            && self.does_spelled_role(base, inner, value) == Some(true);
                    }
                }
                "buf8" | "blob8" | "buf16" | "buf32" | "buf64" | "blob16" | "blob32" | "blob64" => {
                    if let ValueView::Instance { class_name, .. } = value.view() {
                        let cn = class_name.resolve();
                        if crate::runtime::utils::is_buf_or_blob_class(&cn)
                            && !cn.starts_with("utf")
                        {
                            return true;
                        }
                    }
                    return false;
                }
                "Hash" | "Associative" => {
                    let HashTypeArguments {
                        value: value_type,
                        key: key_type,
                        default,
                    } = HashTypeArguments::parse(inner);
                    if let ValueView::Hash(_) = value.view() {
                        // Check container type metadata first (typed hashes)
                        if let Some(metadata) = self.types.container_type_metadata(value) {
                            if base == "Hash" {
                                let own_default = match metadata.declared_type.as_deref() {
                                    Some(declared) => HashTypeArguments::of_type(declared)
                                        .and_then(|args| args.default),
                                    // `:{ }` is a `Hash[Mu,Mu,Any]`.
                                    None if metadata.value_type.is_empty() => Some("Any"),
                                    None => None,
                                };
                                let default_ok = match (own_default, default) {
                                    (Some(actual), Some(expected)) => {
                                        self.type_argument_is(actual, expected)
                                    }
                                    (None, None) => true,
                                    _ => false,
                                };
                                let of = match metadata.value_type.as_str() {
                                    "" => "Mu",
                                    of => of,
                                };
                                let value_ok = default_ok && self.type_argument_is(of, value_type);
                                let key_ok = match (metadata.key_type.as_deref(), key_type) {
                                    (Some(actual), Some(expected)) => {
                                        self.type_argument_is(actual, expected)
                                    }
                                    (None, None) => true,
                                    _ => false,
                                };
                                return value_ok && key_ok;
                            }
                            let (vt_base, _) = strip_type_smiley(value_type);
                            let (mvt_base, _) = strip_type_smiley(&metadata.value_type);
                            let value_ok = vt_base == "Mu"
                                || vt_base == "Any"
                                || self.type_argument_conforms(mvt_base, vt_base);
                            let key_ok = if let Some(kt) = key_type {
                                let (kt_base, _) = strip_type_smiley(kt);
                                if let Some(ref mkt) = metadata.key_type {
                                    let (mkt_base, _) = strip_type_smiley(mkt);
                                    Self::type_matches(kt_base, mkt_base)
                                        || Self::type_matches(mkt_base, kt_base)
                                        || kt_base == "Mu"
                                        || kt_base == "Any"
                                } else {
                                    kt_base == "Str" || kt_base == "Any" || kt_base == "Mu"
                                }
                            } else {
                                true
                            };
                            return value_ok && key_ok;
                        }
                        // An untyped Hash is a distinct type from `Hash[Int]`,
                        // however well its values fit, as an untyped Array is
                        // from `Array[Int]` (#23085).
                        return false;
                    }
                    if !matches!(value.view(), ValueView::ParametricRole { .. }) {
                        return matches!(base, "Positional" | "Associative")
                            && self.does_spelled_role(base, inner, value) == Some(true);
                    }
                }
                "Callable" | "Code" | "Sub" | "Routine" | "Block" | "Method" => {
                    if base == "Callable"
                        && let Some(matches) = self.callable_mixin_matches(value, inner)
                    {
                        return matches;
                    }
                    // The `Callable[T]` type object itself, which a typed
                    // `&` variable holds by default (`my Int &cb`).
                    if base == "Callable"
                        && let ValueView::ParametricRole {
                            base_name,
                            type_args,
                        } = value.view()
                        && base_name.as_str() == "Callable"
                        && type_args.len() == 1
                    {
                        let expected = self.type_arg_value_from_name(inner);
                        return self.parametric_arg_subtypes(&type_args[0], &expected);
                    }
                    // Callable[ReturnType] — check if value is callable and has a matching return type
                    if value.as_sub().is_some()
                        || matches!(
                            value.view(),
                            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                        )
                    {
                        // Only a routine that declares a return type composes
                        // `Callable[T]`; a plain `sub {}` is no `Callable[Mu]`
                        // either (rakudo, #16461).
                        let Some(return_type) = self.callable_return_type(value) else {
                            return false;
                        };
                        return Self::type_matches(&return_type, inner)
                            || self.type_matches_value(
                                inner,
                                &Value::package(Symbol::intern(&return_type)),
                            );
                    }
                    return false;
                }
                "Buf" | "Blob" => {
                    if let ValueView::ParametricRole {
                        base_name,
                        type_args,
                    } = value.view()
                        && base_name.as_str() == base
                        && type_args.len() == 1
                    {
                        let expected = self.type_arg_value_from_name(inner);
                        return self.parametric_arg_subtypes(&type_args[0], &expected);
                    }
                    if let ValueView::Instance { class_name, .. } = value.view() {
                        return crate::runtime::types::type_matching_static::parametric_blob_buf_instance_matches(
                            base,
                            inner,
                            class_name.as_str(),
                        );
                    }
                    return false;
                }
                "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash" => {
                    // Parameterized QuantHash (`Set[Str]`, `Bag[Int]`, ...). The
                    // element type lives in the container's `key_type` metadata
                    // (see `methods_quanthash_ctor`); the base name pins the exact
                    // mutable/immutable variant.
                    let kind_ok = match value.view() {
                        ValueView::Set(_, m) => (base == "Set" && !m) || (base == "SetHash" && m),
                        ValueView::Bag(_, m) => (base == "Bag" && !m) || (base == "BagHash" && m),
                        ValueView::Mix(_, m) => (base == "Mix" && !m) || (base == "MixHash" && m),
                        _ => false,
                    };
                    if !kind_ok {
                        return false;
                    }
                    let (inner_base, _) = strip_type_smiley(inner);
                    if inner_base == "Mu" || inner_base == "Any" {
                        return true;
                    }
                    if let Some(metadata) = self.types.container_type_metadata(value)
                        && let Some(ref kt) = metadata.key_type
                    {
                        let (kt_base, _) = strip_type_smiley(kt);
                        // Compare the nominal element type, folding a coercion
                        // element type (`Int()`) to its target (`Int`) on both
                        // sides so `Set[Int()]` matches its own instances.
                        let fold = |t: &str| -> String {
                            parse_coercion_type(t)
                                .map(|(target, _)| target.to_string())
                                .unwrap_or_else(|| t.to_string())
                        };
                        let (want, have) = (fold(inner_base), fold(kt_base));
                        return want == have
                            || Self::type_matches(&want, &have)
                            || Self::type_matches(&have, &want);
                    }
                    // An unparameterized container does not satisfy a
                    // parameterized constraint (Any/Mu handled above).
                    return false;
                }
                _ => {}
            }
        }
        // A type-name constraint may be an env-bound alias (e.g. `::T`, an
        // imported short name) -> follow it. BUT never let such an alias shadow a
        // core builtin type: declaring a user class like `Foo::Any` registers an
        // unqualified `Any` env binding, and following it here would make
        // `42 ~~ Any` (and untyped-param binding, which checks `Any`) resolve to
        // the user `Foo::Any` and wrongly fail. Core type names always mean the
        // core type in type matching. Nor inside a `CORE::`-pinned check, where
        // a registered name is that type (#23111).
        if !crate::runtime::utils::is_known_type_constraint(constraint)
            && !(self.types.core_pin_depth > 0 && self.has_type_direct(constraint))
            && let Some(bound_val) = self.type_name_binding(constraint)
            && let ValueView::Package(bound) = bound_val.view()
            && bound.as_str() != constraint
        {
            return self.type_matches_value_why(bound.as_str(), value, why);
        }
        // Handle type smileys (:U, :D, :_)
        let (base_constraint, smiley) = strip_type_smiley(constraint);
        if let Some(smiley) = smiley {
            let type_ok = self.type_matches_value_why(base_constraint, value, why);
            if !type_ok {
                return false;
            }
            return match smiley {
                // A smiley tests concreteness (`nqp::isconcrete`), not
                // `.defined`: `Empty` and a `Failure` are concrete instances
                // even though `.defined` is False for them.
                ":U" => !crate::runtime::types::value_is_concrete(value),
                ":D" => crate::runtime::types::value_is_concrete(value),
                ":_" => true,
                _ => true,
            };
        }

        // Drop the registry guard before the body: it evaluates the subset's `where`
        // predicate (user code re-entry), which would deadlock under a held read lock.
        let subset = self.types.registry().subsets.get(constraint).cloned();
        if let Some(subset) = subset {
            return self.check_registered_subset(constraint, &subset, value, why);
        }
        // `R[Int]` is done by what composed or mixed in that application of
        // `R`, or a role that is itself declared to do it.
        if let Some((base, inner)) = crate::runtime::types::parse_generic_constraint(constraint)
            && self.types.is_role_type_name(base)
            && let Some(does) = self.does_spelled_role(base, inner, value)
        {
            return does;
        }
        if let ValueView::ParametricRole {
            base_name,
            type_args,
        } = value.view()
        {
            if let Some((constraint_base, constraint_args)) =
                Self::parse_parametric_type_name(constraint)
            {
                let expected_args = constraint_args
                    .iter()
                    .map(|arg| self.type_arg_value_from_name(arg))
                    .collect::<Vec<_>>();
                let does = self.role_application_does(
                    base_name.as_str(),
                    type_args,
                    &constraint_base,
                    Some(&expected_args),
                );
                if does || self.types.is_role_type_name(&constraint_base) {
                    return does;
                }
            }
            let constraint_base = Self::parse_parametric_type_name(constraint)
                .map(|(base, _)| base)
                .unwrap_or_else(|| crate::runtime::types::optional_type_object_name(constraint));
            if base_name.as_str() == constraint_base
                || self.curried_role_does(base_name.as_str(), type_args, &constraint_base)
            {
                return true;
            }
        }
        // Role constraints should accept composed role instances/mixins.
        // Use resolve_role_key to handle qualified names (e.g. GH2613::R1 -> R1).
        let resolved_constraint = self.resolve_role_key(constraint).map(|s| s.to_string());
        let effective_constraint = resolved_constraint.as_deref().unwrap_or(constraint);
        if resolved_constraint.is_some() && value.does_check(effective_constraint) {
            return true;
        }
        // Builtin roles such as Awaitable are represented by the builtin type
        // catalog rather than a registered RoleDef. Let the value-level role
        // check consume that same catalog for builtin type objects and native
        // Promise/Channel values.
        if effective_constraint == "Awaitable" && value.does_check(effective_constraint) {
            return true;
        }
        // Type-object checks: Package values should respect declared class/role ancestry.
        if let ValueView::Package(package_name) = value.view() {
            if Self::type_matches(constraint, package_name.as_str()) {
                return true;
            }
            // An INDIVIDUAL parametric role (the value of a `role` declaration
            // expression) type-checks exactly like the group it belongs to:
            // `my $r = (role R { }); $r ~~ R` is True. See
            // `types/role_candidate.rs`.
            if let Some((group, _)) = self.types.role_candidate_group(package_name.as_str())
                && (Self::type_matches(constraint, &group)
                    || self.types.role_is_subtype(&group, constraint))
            {
                return true;
            }
            // ADR-0047: `package_name` may be the BARE type name as written in
            // source (e.g. from `Parameter.type`/`subset X of Y` reflection,
            // which never goes through env) while the actual registry key for
            // a lexically-scoped `my class`/`my grammar` carries a mangled
            // `\u{0}<decl-id>` suffix. Every registry-structure lookup below
            // (MRO, composed roles, role candidates) must key on the REAL
            // identity or it silently finds nothing for a lexical class
            // reached this way — e.g. `subset LoggedIn of MySession where
            // ...` then `LoggedIn ~~ Cro::HTTP::Auth` from a different file
            // that never bound `MySession` in its own env. The plain string
            // bridge just above stays keyed on the bare name (a caller that
            // already passes a mangled constraint must still match unchanged).
            // A value whose type name is itself a registered type is that type:
            // a `my class Inner` in the running scope does not turn the
            // package class `Inner` handed in as an argument into itself
            // (#18175; a closure's capture answers `Inner` before its callers).
            // The type object `Int` is the core one next to a `my class Int`,
            // whose own has the storage name (#25425).
            let package_str = package_name.resolve();
            let registry_key = if self.has_type_direct(&package_str)
                || crate::ast::core_named_type::is_core_type_name(&package_str)
            {
                package_str.to_string()
            } else {
                self.resolve_lexical_type_key(&package_str)
                    .unwrap_or_else(|| package_str.to_string())
            };
            let subset_base = self
                .types.registry()
                .subsets
                .get(&registry_key)
                .map(|subset| subset.base.clone());
            if let Some(subset_base) = subset_base {
                // `subset_base` is likewise the bare name as written in the
                // `subset X of Y` declaration; resolve it the same way before
                // the recursive `type_matches_value` call, which is what
                // actually walks `Y`'s MRO/composed roles.
                let resolved_base = if crate::ast::core_named_type::is_core_type_name(&subset_base)
                {
                    subset_base
                } else {
                    self.resolve_lexical_type_key(&subset_base)
                        .or_else(|| self.resolve_enum_type_key(&subset_base))
                        .unwrap_or(subset_base)
                };
                if constraint == package_name.resolve()
                    || self.type_matches_value(
                        constraint,
                        &Value::package(Symbol::intern(&resolved_base)),
                    )
                {
                    return true;
                }
            }
            let mro = self.types.class_mro(&registry_key);
            if mro
                .iter()
                .any(|parent| Self::type_matches(effective_constraint, parent.as_str()))
            {
                return true;
            }
            // A built-in type's composed roles are catalog data (ADR-0051 P2):
            // `Distribution::Path` does `Distribution` without inheriting it.
            if crate::builtin_types::catalog::builtin_type_has_role(
                &registry_key,
                effective_constraint,
            ) {
                return true;
            }
            // A composed *built-in* role brings its own parents (`Real does
            // Numeric`), and neither the parent nor the constraint naming it is
            // a user-declared role, so the registry walk below — gated on
            // `resolved_constraint` — never reaches them.
            {
                let mut stack: Vec<Symbol> = mro.to_vec();
                stack.extend(self.types.registry().composed_roles_seed(&mro));
                let mut seen = HashSet::new();
                while let Some(role_name) = stack.pop() {
                    if !seen.insert(role_name) {
                        continue;
                    }
                    for rp in Registry::builtin_role_parents(role_name.as_str()) {
                        if Self::type_matches(effective_constraint, rp) {
                            return true;
                        }
                        stack.push(Symbol::intern(rp));
                    }
                }
            }
            // Check transitive role composition through class_composed_roles and role_parents
            if resolved_constraint.is_some() {
                // Seed from the registry (composed roles over the MRO); the divergent
                // transitive walk below stays inline because its parent gate
                // (`resolve_role_key`) re-enters the registry/env and must not run
                // under a held guard.
                let mut role_stack = self.types.registry().composed_roles_seed(&mro);
                // A punned role's synthetic ClassDef MRO starts at Any, while
                // its composed-role membership is keyed by the pun's own name.
                // Include that key explicitly so a type object such as R04
                // satisfies an inherited R01:U invocant constraint just as an
                // R04 instance does.
                if let Some(composed) = self
                    .types.registry()
                    .class_composed_roles
                    .get(package_name.as_str())
                {
                    role_stack.extend(composed.iter().map(|role| {
                        Symbol::intern(
                            role.split_once('[')
                                .map(|(base, _)| base)
                                .unwrap_or(role.as_str()),
                        )
                    }));
                }
                let mut seen_roles = HashSet::new();
                while let Some(role_name) = role_stack.pop() {
                    if !seen_roles.insert(role_name) {
                        continue;
                    }
                    if Self::type_matches(effective_constraint, role_name.as_str()) {
                        return true;
                    }
                    if let Some(rparents) = self.types.registry().role_parents.get(role_name.as_str()) {
                        for rp in rparents {
                            let rp_base = rp.split_once('[').map(|(b, _)| b).unwrap_or(rp.as_str());
                            if self.resolve_role_key(rp_base).is_some() {
                                role_stack.push(Symbol::intern(rp_base));
                            }
                        }
                    }
                    // A built-in role's own parents are not in the registry, and
                    // `resolve_role_key` cannot find them either, so push them
                    // unconditionally — `Real does Numeric` is as true for a
                    // user class as a declared composition would be.
                    for rp in Registry::builtin_role_parents(role_name.as_str()) {
                        role_stack.push(Symbol::intern(rp));
                    }
                }
            }
            if let Some(constraint_base) = constraint.split_once('[').map(|(base, _)| base)
                && mro.iter().any(|parent| {
                    parent.as_str() == constraint_base || parent.starts_with(&format!("{constraint_base}["))
                })
            {
                return true;
            }
            let pkg_resolved = registry_key.clone();
            let pkg_base = pkg_resolved
                .split_once('[')
                .map(|(b, _)| b)
                .unwrap_or(&pkg_resolved);
            if self.types.is_role_type_name(pkg_base) {
                // For role groups, use candidate-specific parents:
                // - Curried roles (e.g. R[Int]): use parametric candidate's parents
                // - Bare role name: use non-parametric candidate's parents
                let candidate_parents =
                    self.types.registry()
                        .role_candidates
                        .get(pkg_base)
                        .and_then(|candidates| {
                            if pkg_resolved.contains('[') {
                                // Curried: find the parametric candidate
                                candidates
                                    .iter()
                                    .find(|c| !c.type_params.is_empty())
                                    .map(|c| c.parents.clone())
                            } else {
                                // Bare: find the non-parametric candidate
                                candidates
                                    .iter()
                                    .find(|c| c.type_params.is_empty())
                                    .map(|c| c.parents.clone())
                            }
                        });
                let initial_parents =
                    candidate_parents.unwrap_or_else(|| self.types.registry().role_parents_of(pkg_base));
                let mut stack: Vec<String> = initial_parents;
                let mut seen = HashSet::new();
                while let Some(parent) = stack.pop() {
                    if !seen.insert(parent.clone()) {
                        continue;
                    }
                    if Self::type_matches(effective_constraint, &parent) {
                        return true;
                    }
                    // Walk parent's MRO for transitive parent matching
                    let parent_mro = self.types.class_mro(&parent);
                    if parent_mro
                        .iter()
                        .any(|p| Self::type_matches(effective_constraint, p.as_str()))
                    {
                        return true;
                    }
                    // Also check composed roles of the parent class
                    if let Some(composed) = self.types.registry().class_composed_roles.get(&parent) {
                        for cr in composed {
                            let cr_base = cr.split_once('[').map(|(b, _)| b).unwrap_or(cr.as_str());
                            if Self::type_matches(effective_constraint, cr_base) {
                                return true;
                            }
                        }
                    }
                    for rp in self.types.registry().role_parents_of(&parent) {
                        stack.push(rp);
                    }
                }
            }
        }
        // Check Instance class name against constraint (including parent classes)
        if let ValueView::Instance { class_name, .. } = value.view() {
            // `as_str` hands out the interned `&'static str`; `resolve()` would
            // allocate a fresh `String` on every one of the four uses below, on
            // a path a `Buf.push` loop reaches twice per push (#7696).
            let cn = class_name.as_str();
            // A built-in `Iterator` is a `PredictiveIterator` when it knows how
            // many elements it has left (a reified list, array or range, a
            // finite `comb`); a lazy `map`/`grep` stream, a `squish` scan and
            // an unending source are plain iterators, as in rakudo. The class
            // name is the same for both, so the attributes decide
            // (`dispatch_shape::iterator_kind`).
            // The `Seq.from-loop(&body)` iterator is an internal class that is
            // still an `Iterator` (rakudo's `Rakudo::Iterator::Loop`).
            if matches!(cn, "FromLoopIterator" | "HeadIterator" | "RegexCombIterator")
                && matches!(constraint, "Iterator" | "Iterator:D")
            {
                return true;
            }
            if cn == "Iterator"
                && constraint == "PredictiveIterator"
                && value.receiver_shape() == Some(crate::value::DispatchShape::PredictiveIterator)
            {
                return true;
            }
            // ADR-0047: a lexical `my class`/`my grammar` instance's own
            // `class_name` is the unconditionally-mangled storage identity
            // (`Foo\u{0}<decl-id>`), never the bare source-written name. A
            // plain `constraint == "Foo"` (the overwhelmingly common case --
            // `Item.new() ~~ Item`, or `has Item @!items` type-checking a
            // freshly pushed `Item.new()`) must still match: try the
            // user-facing (demangled) name too, not just the raw mangled
            // string. Trying the raw string FIRST keeps a caller that already
            // passes a mangled constraint (e.g. a recursive same-identity
            // check elsewhere in this file) working unchanged.
            // `Any` is the exception: `type_matches` answers it for every
            // name, but a user class declared `is Mu` has no `Any` in its MRO
            // and so is not an `Any`. Its MRO is authoritative.
            if constraint == "Any" && self.types.registry().classes.contains_key(cn) {
                let mro = self.types.class_mro(cn);
                if mro.iter().any(|p| *p == crate::sym!("Mu"))
                    && !mro.iter().any(|p| *p == crate::sym!("Any"))
                {
                    return false;
                }
            }
            // A declared class that shadows a built-in type's name (`my class
            // Instant {}`) is not that built-in: the static rules below know
            // the built-in by name, so only its own name matches here and its
            // parents answer the rest (ADR-11276 §9.153).
            let shown = crate::value::user_facing_type_name(cn);
            let shadows_builtin = crate::builtin_types::catalog::builtin_type_info(&shown)
                .is_some()
                && (self.types.user_declared_classes.contains(cn)
                    || self.types.user_declared_classes.contains(shown.as_ref()));
            if shadows_builtin {
                // A name pinned to the core type is not the class that took
                // it over (#24407).
                if constraint == cn
                    || (constraint == shown.as_ref() && self.types.core_pin_depth == 0)
                    || constraint == "Mu"
                {
                    return true;
                }
            } else if Self::type_matches(constraint, cn)
                // A type minted under an earlier type's name is a different
                // type: the demangled name is not its identity (#14711).
                // Neither is a registered type that the constraint names by
                // that spelling: a block's `my class K` instance is no
                // instance of the unit's package `class K` (#21834).
                || (!crate::runtime::metamodel_new_type::is_minted_type_name(cn)
                    && Self::type_matches(constraint, &shown)
                    && !self.names_other_registered_type(constraint, cn))
            {
                return true;
            }
            // Buf/Blob hierarchy: Buf[uint8] isa Buf, buf8 isa Buf, etc.
            if (constraint == "Buf" || constraint == "Blob")
                && crate::runtime::utils::is_buf_or_blob_class(cn)
            {
                // Buf constraint accepts any Buf-like, Blob constraint accepts any Blob-like
                if constraint == "Buf" && crate::runtime::utils::is_buf_like_class(cn) {
                    return true;
                }
                if constraint == "Blob" {
                    return true; // All Buf/Blob types are Blob (Buf inherits Blob)
                }
            }
            // blob8/buf8 aliases: blob8 == Blob[uint8], etc.
            if crate::runtime::utils::is_buf_or_blob_class(constraint)
                && crate::runtime::utils::is_buf_or_blob_class(cn)
            {
                let nc = crate::runtime::utils::normalize_buf_type_name(constraint);
                let nv = crate::runtime::utils::normalize_buf_type_name(cn);
                if nc == nv {
                    return true;
                }
                if nc.starts_with("Blob") && nv.starts_with("Buf") {
                    let ci = nc.split_once('[').map(|(_, i)| i.trim_end_matches(']'));
                    let vi = nv.split_once('[').map(|(_, i)| i.trim_end_matches(']'));
                    if ci.is_none() || ci == vi {
                        return true;
                    }
                }
            }
            // Check parent classes of the instance
            if let Some(class_def) = self.types.registry().classes.get(cn) {
                for parent in class_def.parents.clone() {
                    if Self::type_matches(constraint, &parent) {
                        return true;
                    }
                }
            }
            // Check MRO (handles built-in type hierarchies like Match -> Capture -> Cool)
            let mro = self.types.class_mro(cn);
            if mro.iter().any(|parent| {
                // A class may be a subclass of the very type it hides
                // (`my class DateTime is DateTime`).
                !(shadows_builtin
                    && (parent.as_str() == cn
                        || (parent.as_str() == shown.as_ref() && cn == shown.as_ref())))
                    && Self::type_matches(constraint, parent.as_str())
            })
            {
                return true;
            }
            // Catalog roles of a built-in class (ADR-0051 P2), see the
            // type-object twin above.
            if crate::builtin_types::catalog::builtin_type_has_role(cn, constraint) {
                return true;
            }
            // Check composed roles for the instance's class (and its MRO),
            // transitively through each role's own parents. The walk is not
            // gated on `constraint` being a *user-declared* role: a role may
            // compose a BUILT-IN one (`role R does Real`), and `Real` is not in
            // `registry().roles`, so gating there made every instance of a class
            // composing such a role fail `~~ Real`. For the same reason parents
            // are pushed unconditionally — mirroring the `.does` introspection
            // walk in `methods_classhow_dispatch`.
            {
                // `mro` above is the same `Arc` this walk needs; recomputing it
                // re-entered the registry for a second String-keyed lookup on
                // every call (#7696).
                let mut role_stack = self.types.registry().composed_roles_seed(&mro);
                // A role the class inherits from (`class C is Real`) stands in
                // the MRO as a class, and does its own parents all the same.
                for parent in mro.iter() {
                    let roles = crate::runtime::Registry::builtin_role_parents(parent.as_str());
                    if !roles.is_empty() && !(shadows_builtin && parent.as_str() == shown.as_ref()) {
                        role_stack.extend(roles.iter().map(|role| Symbol::intern(role)));
                    }
                }
                let mut seen_roles = HashSet::new();
                while let Some(role_name) = role_stack.pop() {
                    if !seen_roles.insert(role_name) {
                        continue;
                    }
                    if Self::type_matches(constraint, role_name.as_str()) {
                        return true;
                    }
                    for rp in self.types.registry().role_parents_of(role_name.as_str()) {
                        let rp_base = rp.split_once('[').map(|(b, _)| b).unwrap_or(rp.as_str());
                        role_stack.push(Symbol::intern(rp_base));
                    }
                }
            }
            // A grammar's parse cursor is a `Match` by SHAPE, whatever its
            // grammar's registration looks like (raku: `Grammar` IS a `Match`
            // subclass, so a cursor reports the grammar's own class name). The
            // MRO walk above gets there for a grammar declared as a statement
            // — its `Grammar` parent reaches `Match` through the builtin type
            // catalog — but an ANONYMOUS grammar (`my grammar { … }`) is
            // registered as a bare package with no parents, so its cursor would
            // relate to no type at all. `isa_check` answers `Match`/`Capture`/
            // `Cool` from the value's shape, which is the authority here.
            if value.is_match_instance() && value.isa_check(constraint) {
                return true;
            }
            // An instance's type identity is otherwise fully determined by its
            // class name, parents, MRO, and composed roles (all checked above).
            // Do NOT fall through to the generic `value_type_name` fallback,
            // which reports every instance as "Any" — that wrongly accepts a
            // `Mu.new` instance for an `Any` constraint (`Mu` is a direct
            // subtype of `Mu`, not `Any`). The checks above already match
            // `Any`/`Mu`/`Cool`/... via the MRO for ordinary classes.
            return false;
        }
        // Mixin allomorphic types: check both inner type and mixin type keys
        if let ValueView::Mixin(inner, mixins) = value.view() {
            // Check allomorphic type names first (IntStr, NumStr, RatStr, ComplexStr, Allomorph)
            if value.isa_check(constraint) {
                return true;
            }
            if self.type_matches_value_unviewed(constraint, inner) {
                return true;
            }
            // A value mixin's override key is the *value's* type name, but
            // composing a value never makes the object do that type in raku:
            // `1 but "hi" ~~ Str` is `False` (only a genuine allomorph such as
            // `<42>` is `~~ Str`), and likewise for `1 but True ~~ Bool` and
            // `1 but C.new ~~ C`. So the by-key match only applies to maps
            // that are NOT value mixins.
            if crate::value::types::mixin_key_is_type(inner, mixins, constraint) {
                return true;
            }
            // A mixed-in role may itself compose other roles
            // (`role R1 does R2 {}`): `$x but R1` / `$attr does R1` must
            // then match R2 as well. Walk the transitive role-composition
            // graph from every mixed-in role marker.
            for key in mixins.keys() {
                if let Some(role_name) = key.strip_prefix("__mutsu_role__")
                    && (role_name == effective_constraint
                        || crate::qualified::last_segment(Symbol::intern(role_name))
                            == crate::qualified::last_segment(Symbol::intern(effective_constraint))
                        || self.types.role_is_subtype(role_name, effective_constraint)
                        || self.types.role_is_subtype(role_name, constraint))
                {
                    return true;
                }
            }
            if self
                .classes_from_mixed_in_roles(value)
                .contains(&Symbol::intern(effective_constraint))
            {
                return true;
            }
        }
        // A RakuAST node or type object answers from rakudo's measured
        // hierarchy (`src/rakuast/hierarchy.tsv`): its MRO and the roles it
        // does, rather than the static `type_matches` name table.
        if constraint.starts_with("RakuAST::") {
            match value.view() {
                ValueView::RakuAst(node) => {
                    return crate::rakuast::type_object_does(node.class.printed_name(), constraint);
                }
                ValueView::Package(name) if name.as_str().starts_with("RakuAST::") => {
                    return crate::rakuast::type_object_does(name.as_str(), constraint);
                }
                _ => {}
            }
        }
        // Last resort: a parameterization whose type argument is a `constant`
        // type alias (`constant intptr = uint64; my CArray[intptr] $x`). The
        // *value* already carries the resolved spelling, because evaluating
        // `CArray[intptr]` resolves the alias, so the two only differ in the
        // declared constraint. Resolving here rather than on entry keeps the hot
        // path free of the env lookup — nothing that already matched reaches it.
        if constraint.contains('[') {
            let resolved = self.resolved_type_capture_name(constraint);
            if resolved != constraint {
                return self.type_matches_value(&resolved, value);
            }
        }
        // A `constant` bound to a mixin TYPE OBJECT (`constant StrType = Str
        // but Type`) names the type `Str+{Type}`: a value matches it when it
        // is a `Str` that also does every mixed-in role -- not by identity
        // with the type object, as for a value constant below.
        if let Some(matched) = self.mixin_type_constant_matches(constraint, value) {
            return matched;
        }
        // A `constant` bound to a value, written where a type goes
        // (`constant TAU = 6.28; sub f(TAU $x)`): rakudo turns it into a value
        // constraint, and smartmatching a definite value is `===`. Also last
        // resort, for the same reason as above -- a real type name never
        // reaches here with a match still possible.
        if !crate::runtime::utils::is_known_type_constraint(constraint)
            && let Some(bound) = self.constraint_value(constraint)
        {
            if matches!(bound.view(), ValueView::Instance { .. }) {
                return self.value_constraint_accepts(&bound, value);
            }
            self.warm_which_identity_for_identity(value);
            self.warm_which_identity_for_identity(&bound);
            return crate::runtime::values_identical(value, &bound);
        }
        // A `native`-declared type (`our native size_t is Int is repr<P6int>`,
        // upstream `NativeCall::Types`) binds a value of the type its REPR
        // boxes to, as a core native does: `size_t $n` takes an Int (#11555).
        if !matches!(value.view(), ValueView::Package(_))
            && let Some(repr) = self
                .types.native_decl(crate::runtime::types::strip_type_smiley(constraint).0)
                .and_then(|decl| decl.repr)
        {
            let boxed = match repr.as_str() {
                "P6int" => "Int",
                "P6num" => "Num",
                "P6str" => "Str",
                _ => return false,
            };
            return self.type_matches_value(boxed, value);
        }
        // Registered RakuAST type objects have their own hierarchy, including
        // semantic ancestors (`IntLiteral` isa `Term` isa `Expression`) that
        // cannot be derived from namespace spelling alone.
        if let ValueView::Package(package_name) = value.view() {
            let resolved = package_name.resolve();
            if resolved.starts_with("RakuAST::") && constraint.starts_with("RakuAST::") {
                return value.isa_check(constraint);
            }
            // For other Package (type object) values, use the package name as
            // the type so that e.g. Junction (which is Mu, not Any) is correctly
            // rejected when the constraint is Any.
            return Self::type_matches(constraint, &resolved);
        }
        // ADR-0019 E1b: authoritative TypeId classifier chain (was a single
        // `value_type_name` string) — see `Interpreter::dispatch_owner_chain`
        // and `todo/deep/adr0019-e1-typeid-receiver-owner.md`. Walking the
        // whole chain (not just its first element) is required, not merely
        // more thorough: an Enum value's chain is `[EnumType, Int, Cool, Any,
        // Mu]` (V3 -- `value_type_name` collapsed it to the single name
        // "Int"), and a plain `Int` constraint must still match an enum value
        // through the `Int` link further down the chain, which a single-name
        // swap to `EnumType` alone would have broken. Role membership (a
        // Mixin's applied roles) was already checked above by name via
        // `mixins.keys()`, so this uses the un-skipped `dispatch_mro` --
        // finding a role name here again by literal `type_matches` equality
        // is harmless (it can only re-confirm a match the constraint author
        // wrote as the bare role name).
        self.dispatch_mro(value)
            .iter()
            .any(|t| Self::type_matches(constraint, t.as_str()))
    }

}

/// The text of a string literal spelled `'...'` or `"..."` with nothing
/// that would need evaluating (no backslash; in double quotes no `$`,
/// `@`, `%`, `&` or `{`). `None` for anything else.
// Cost: O(n), n = length of the spelling.
fn plain_quoted_literal(spelling: &str) -> Option<&str> {
    let inner = spelling
        .strip_prefix('\'')
        .and_then(|rest| rest.strip_suffix('\''))
        .filter(|inner| !inner.contains(['\'', '\\']))
        .or_else(|| {
            spelling
                .strip_prefix('"')
                .and_then(|rest| rest.strip_suffix('"'))
                .filter(|inner| !inner.contains(['"', '\\', '$', '@', '%', '&', '{']))
        })?;
    Some(inner)
}

/// Whether one argument of a curried role's recorded name is a named
/// argument (`:value-type`, `:v(1)`) rather than a positional type.
// Cost: O(1).
pub(super) fn is_named_type_arg_spelling(arg: &str) -> bool {
    arg.starts_with(':') || arg.contains('\t') || arg.contains("=>")
}

/// Whether `value` is a plain `Int`, `Num`, `Str` or `Rat` and `constraint`
/// names a different one of those four classes. They are unrelated classes
/// in Raku, so no coercion, mixin or role can make one accept the other.
// Cost: O(1).
fn core_scalar_classes_are_disjoint(value: &Value, constraint: &str) -> bool {
    let own = match value.view() {
        ValueView::Int(_) => "Int",
        ValueView::Num(_) => "Num",
        ValueView::Str(_) => "Str",
        ValueView::Rat(..) => "Rat",
        _ => return false,
    };
    own != constraint && matches!(constraint, "Int" | "Num" | "Str" | "Rat")
}

pub(crate) fn split_generic_args(inner: &str) -> Vec<&str> {
    let mut args = Vec::new();
    let mut start = 0;
    let mut depth: usize = 0;
    for (index, byte) in inner.bytes().enumerate() {
        match byte {
            b'[' | b'(' => depth += 1,
            b']' | b')' => depth = depth.saturating_sub(1),
            b',' if depth == 0 => {
                args.push(inner[start..index].trim());
                start = index + 1;
            }
            _ => {}
        }
    }
    args.push(inner[start..].trim());
    args
}

/// Record in `why` the exception raised by a subset `where` predicate that
/// failed by throwing (a `fail "msg"` inside the `where`). Only genuine
/// exceptions are kept, the runtime's own included — a control-flow signal
/// (`return`/`last`/…) is not a type-check message. See
/// [`Interpreter::type_matches_value_why`].
// Cost: O(1).
pub(super) fn record_subset_where_fail(why: &mut Option<Box<RuntimeError>>, mut e: RuntimeError) {
    if e.is_fail() || e.control.is_none() {
        // A `fail` in the predicate has no routine of its own to return a
        // `Failure` from: as in rakudo, it throws its exception, so it must
        // not unwind on to the caller's routine as a `fail` signal.
        if e.is_fail() {
            e.control = None;
        }
        *why = Some(Box::new(e));
    }
}

impl Interpreter {
    /// Whether `name` is the type object of an enum whose values are all
    /// `Int`s (`enum E <a b>`), an `Int` subtype.
    // Cost: O(v), v = the enum's variants.
    pub(crate) fn is_int_enum_type_name(&self, name: &str) -> bool {
        let Some(key) = self.resolve_enum_type_key(name) else {
            return false;
        };
        self.types.registry()
            .enum_types
            .get(key.as_str())
            .is_some_and(|variants| {
                !variants.is_empty()
                    && variants
                        .iter()
                        .all(|(_, v)| matches!(v, crate::value::EnumValue::Int(_)))
            })
    }
}

impl Interpreter {
    /// Whether `constraint` names a subset this unit's code declared under a
    /// core type's name (`subset Int of Any where ...`), which the core scalar
    /// check must not answer for: the subset's `where` decides (#19013). A
    /// module's own `Int` is still the core type.
    // Cost: O(1) when no such subset was declared; otherwise one registry
    // probe.
    pub(crate) fn core_name_subset_applies(&self, constraint: &str) -> bool {
        if !self.types.core_scalar_name_subset {
            return false;
        }
        let name = constraint.strip_suffix(":D").unwrap_or(constraint);
        // A block's `my subset` is bound to its storage name where it is in
        // scope (#24157).
        // `CORE::UInt` is what the scope outside those declarations sees.
        let bound = (self.types.core_pin_depth == 0)
            .then(|| self.env.get(name))
            .flatten()
            .and_then(|value| match value.view() {
                ValueView::Package(storage) if storage.as_str() != name => Some(storage),
                _ => None,
            });
        self.types.registry()
            .subsets
            .get(bound.map_or(name, |storage| storage.as_str()))
            .is_some_and(|def| def.decl_unit == self.current_unit)
    }
}

/// Whether `value`, a plain `Int` / `Num` / `Str` / `Bool` / `Rat` / `FatRat` /
/// `Complex` (or a built-in
/// aggregate, pair or code value, for the few names those always are),
/// trivially satisfies
/// `constraint` because the constraint names one of the value's own core types
/// (optionally `:D`): `Int:D` / `Any:D` / `Cool` for an `Int` argument, the
/// check a CArray element store makes three times per call. Only ever answers
/// yes -- every other shape goes through the full check.
// Cost: O(1), a match on the value's kind and the constraint's length.
#[inline]
/// Whether `name` is one the core scalar check ([`core_scalar_satisfies`])
/// answers by itself, or a native type a typed store settles by the value's
/// tag. A subset declared under one turns those answers off
/// (`TypeState::subsets_keep_core_names`).
// Cost: O(1).
pub(crate) fn is_core_scalar_check_name(name: &str) -> bool {
    matches!(
        name,
        "Int" | "UInt" | "Num" | "Str" | "Bool" | "Rat" | "FatRat" | "Rational" | "Complex"
            | "Numeric" | "Real" | "Cool" | "Any" | "Mu" | "num" | "num64" | "str" | "Callable"
            | "Pair"
    ) || crate::runtime::native_types::is_native_int_type(name)
}

fn core_scalar_satisfies(constraint: &str, value: &Value) -> bool {
    let name = constraint.strip_suffix(":D").unwrap_or(constraint);
    // A Bool, a Str and a plain aggregate take their arms below from the
    // tag (ADR-22594).
    if value.as_bool().is_some() {
        return matches!(
            name,
            "Bool" | "Int" | "UInt" | "Numeric" | "Real" | "Cool" | "Any" | "Mu"
        );
    }
    if value.is_str_value() {
        return matches!(name, "Str" | "Cool" | "Any" | "Mu");
    }
    if (value.is_array_view_value() || value.is_hash_view_value())
        && !value.is_vm_array()
        && !value.is_vm_hash()
    {
        return matches!(name, "Any" | "Mu");
    }
    match value.view() {
        // `int` / `num` are the 64-bit native types: every `Int` view is an
        // `i64`, and a `Num` is a double.
        // Core's `UInt` is `subset UInt of Int where { not .DEFINITE or $_ >= 0 }`:
        // a non-negative `Int` satisfies it without running the `where`.
        ValueView::Int(i) => {
            matches!(
                name,
                "Int" | "Numeric" | "Real" | "Cool" | "Any" | "Mu" | "int"
            ) || (i >= 0 && name == "UInt")
        }
        ValueView::Num(_) => matches!(
            name,
            "Num" | "Numeric" | "Real" | "Cool" | "Any" | "Mu" | "num"
        ),
        ValueView::Str(_) => matches!(name, "Str" | "Cool" | "Any" | "Mu"),
        // `Bool` is an `Int` enum: `True ~~ Int` and its parents hold, while
        // the native `int` and `Enumeration` do not (rakudo answers False to
        // both), so those take the full check.
        ValueView::Bool(_) => matches!(
            name,
            "Bool" | "Int" | "UInt" | "Numeric" | "Real" | "Cool" | "Any" | "Mu"
        ),
        // A `Rat` / `FatRat` does `Rational`, hence `Real` and `Numeric`; a
        // `Complex` is `Numeric` but not `Real`.
        ValueView::Rat(..) => matches!(
            name,
            "Rat" | "Rational" | "Numeric" | "Real" | "Cool" | "Any" | "Mu"
        ),
        ValueView::FatRat(..) => matches!(
            name,
            "FatRat" | "Rational" | "Numeric" | "Real" | "Cool" | "Any" | "Mu"
        ),
        ValueView::Complex(..) => matches!(name, "Complex" | "Numeric" | "Cool" | "Any" | "Mu"),
        // A built-in aggregate, pair or code value is a concrete `Any` (never a
        // `Junction`, which has its own view); a code value is `Callable`.
        // These are what a binder asks of an untyped or `&`-sigil parameter.
        // A raw native-element `VMArray` (`BOOTIntArray`) is no `Any`; the
        // full check below decides every raw VM collection.
        ValueView::Array(..) | ValueView::Hash(_) if !value.is_vm_array() && !value.is_vm_hash() => {
            matches!(name, "Any" | "Mu")
        }
        ValueView::Pair(..) | ValueView::ValuePair(..) => matches!(name, "Pair" | "Any" | "Mu"),
        ValueView::Sub(_) | ValueView::Routine { .. } => {
            matches!(name, "Callable" | "Any" | "Mu")
        }
        _ => false,
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether the core class `class` composes no role beyond its catalog
    /// roles and the catalog says it does not do `target`. Any composition
    /// the catalog does not list (an `augment`, `.^add_role`) answers `false`,
    /// so the caller runs the full checker.
    // Cost: O(r * c), r = roles composed into the class, c = catalog roles of it.
    fn only_core_roles_composed(&self, class: &str, target: &str) -> bool {
        let Some(info) = crate::builtin_types::catalog::builtin_type_info(class) else {
            return false;
        };
        if crate::builtin_types::catalog::builtin_type_has_role(class, target)
            || info.mro.contains(&target)
        {
            return false;
        }
        let registry = self.registry();
        let Some(composed) = registry.class_composed_roles.get(class) else {
            return true;
        };
        composed.iter().all(|role| {
            let base = role.split_once('[').map(|(b, _)| b).unwrap_or(role);
            info.roles.contains(&base)
        })
    }
}
