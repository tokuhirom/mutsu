use super::*;

impl Value {
    /// Create a decontainerized Proxy value (result of .VAR on a Proxy).
    /// This Proxy won't be auto-FETCHed by method dispatch.
    pub fn proxy_var_object(proxy: Value, _target_var: String) -> Self {
        match proxy.into_repr() {
            ValueRepr::Proxy {
                fetcher,
                storer,
                subclass,
                ..
            } => Value::from_repr(ValueRepr::Proxy {
                fetcher,
                storer,
                subclass,
                decontainerized: true,
                var_object: true,
            }),
            other => Value::from_repr(other),
        }
    }

    /// The container form of a Proxy `.VAR` object: the same FETCH/STORE pair
    /// and subclass attributes, read through FETCH again. What `self` is in a
    /// Proxy subclass's method: Rakudo decontainerizes the invocant on use, so
    /// `self.^name` FETCHes while `self.VAR` is the Proxy (#17459).
    pub fn proxy_container_of_var_object(&self) -> Self {
        match self.clone().into_repr() {
            ValueRepr::Proxy {
                fetcher,
                storer,
                subclass,
                ..
            } => Value::from_repr(ValueRepr::Proxy {
                fetcher,
                storer,
                subclass,
                decontainerized: false,
                var_object: false,
            }),
            other => Value::from_repr(other),
        }
    }

    // ---- Arc-wrapping convenience constructors ----
    pub fn bigint(n: NumBigInt) -> Self {
        Value::BigInt(Arc::new(n))
    }
    pub fn str(s: String) -> Self {
        Value::Str(Arc::new(crate::value::StrBody::Flat(s)))
    }
    /// A `Str` sharing `body`, the payload of another `Str` (a refcount bump).
    // Cost: O(1).
    pub fn str_shared(body: Arc<crate::value::StrBody>) -> Self {
        Value::Str(body)
    }
    /// A `Str` holding an already-built body (e.g. a [`crate::value::StrBody::Slice`]).
    pub fn str_from_body(body: crate::value::StrBody) -> Self {
        Value::Str(Arc::new(body))
    }
    pub fn str_from(s: &str) -> Self {
        Value::Str(Arc::new(crate::value::StrBody::Flat(s.to_string())))
    }
    /// The `IterationEnd` iterator sentinel: as in rakudo, a unique instance of
    /// `Mu` (`.^name` is `Mu`, `.raku` / `.gist` / `.Str` are `IterationEnd`).
    /// Every producer hands out an instance carrying the reserved id
    /// `ITERATION_END_ID`, and instance identity (`=:=`,
    /// `nqp::eqaddr`, `===`) compares ids, so the bareword term and whatever
    /// `pull-one` returned are the same object (#9333) — while a `Str` that
    /// merely spells "IterationEnd" is not the sentinel (#9809).
    // Cost: O(1) (one attribute-cell allocation).
    pub fn iteration_end() -> Self {
        static MU: std::sync::OnceLock<crate::symbol::Symbol> = std::sync::OnceLock::new();
        let class = *MU.get_or_init(|| crate::sym!("Mu"));
        Value::from_repr(ValueRepr::Instance {
            class_name: class,
            attributes: crate::gc::Gc::new(crate::value::InstanceAttrs::new(
                class,
                crate::value::AttrMap::default(),
                crate::value::ITERATION_END_ID,
                false,
            )),
            id: crate::value::ITERATION_END_ID,
        })
    }

    /// Whether this is the `IterationEnd` sentinel (see [`Self::iteration_end`]).
    // Cost: O(1).
    #[inline]
    pub fn is_iteration_end(&self) -> bool {
        // The sentinel is never a lazy Match, and peeking one as an instance
        // would build the attribute map it defers.
        if self.is_lazy_match_value() {
            false
        } else if let Some(inst) = self.as_instance() {
            inst.id == crate::value::ITERATION_END_ID
        } else if self.is_container_ref() {
            // A `pull-one` that hands back a bound attribute (`my $this :=
            // $!value; ... $this` with `$!value := IterationEnd`) returns the
            // cell holding the sentinel; the consumer reads what it holds.
            matches!(
                self.deref_container().as_instance(),
                Some(inst) if inst.id == crate::value::ITERATION_END_ID
            )
        } else {
            false
        }
    }
    /// A regex value over the pattern `s`. A regex is a code object, so even
    /// a runtime-synthesized one gets the closure payload: it has an identity
    /// of its own and a name cell for `Code.set_name`.
    // Cost: O(1) (two allocations; the pattern is moved, not copied).
    pub fn regex(s: String) -> Self {
        Value::regex_closure(Arc::new(s), None, None, None, None, None)
    }
    /// A code-bearing regex literal that closed over `scope` — see
    /// [`crate::value::RegexClosure`]. Views as a plain `Regex`.
    // Cost: O(1), all payload inputs are shared handles.
    pub fn regex_closure(
        pattern: Arc<String>,
        scope: Option<Arc<ValueMap>>,
        signature: Option<Arc<Vec<crate::ast::ParamDef>>>,
        source_tree: Option<Arc<crate::regex_tree::RegexTree>>,
        topic: Option<Value>,
        declared_source: Option<Arc<str>>,
    ) -> Self {
        Value::RegexCaptured(Arc::new(crate::value::RegexClosure {
            pattern,
            scope,
            source_tree,
            signature,
            topic,
            declared_source,
            id: Default::default(),
            name: Default::default(),
        }))
    }

    /// This regex with `params` as its signature, when it carries none: the
    /// body literal of a named `token`/`rule` declared with parameters,
    /// captured by a `&name` reference (`Value::routine_token_capture`), so
    /// a call through the captured value binds them as the declaration
    /// does. `None` when this is not a plain regex or already has one.
    // Cost: O(1) (shared handles; one allocation).
    pub fn with_regex_signature(&self, params: &[crate::ast::ParamDef]) -> Option<Self> {
        if let Some(closure) = self.0.regex_closure_payload() {
            if closure.signature.is_some() {
                return None;
            }
            return Some(Value::regex_closure(
                Arc::clone(&closure.pattern),
                closure.scope.clone(),
                Some(Arc::new(params.to_vec())),
                closure.source_tree.clone(),
                closure.topic.clone(),
                closure.declared_source.clone(),
            ));
        }
        match self.view() {
            ValueView::Regex(pattern) => Some(Value::regex_closure(
                Arc::new(pattern.to_string()),
                None,
                Some(Arc::new(params.to_vec())),
                None,
                None,
                None,
            )),
            _ => None,
        }
    }

    /// Whether this regex value carries the closure payload.
    // Cost: O(1).
    pub fn is_regex_code_payload(&self) -> bool {
        self.0.regex_closure_payload().is_some()
    }

    /// The shared name cell of a regex value's payload: the closure payload
    /// or the adverbs payload. `None` for a plain synthesized `Regex` (a bare
    /// pattern string, never what a literal evaluates to) and for every
    /// non-regex value.
    // Cost: O(1).
    fn regex_name_cell(&self) -> Option<&crate::value::RegexName> {
        if let Some(closure) = self.0.regex_closure_payload() {
            return Some(&closure.name);
        }
        self.0.regex_adverbs_payload().map(|adverbs| &adverbs.name)
    }

    /// The name `Code.set_name` gave this regex, if any.
    // Cost: O(1).
    pub fn regex_name(&self) -> Option<crate::symbol::Symbol> {
        self.regex_name_cell()?.get()
    }

    /// `Code.set_name` on a regex: rename it in place, seen through every
    /// alias. `false` when the value has no payload to hold a name.
    // Cost: O(1).
    pub fn set_regex_name(&self, name: crate::symbol::Symbol) -> bool {
        match self.regex_name_cell() {
            Some(cell) => {
                cell.set(name);
                true
            }
            None => false,
        }
    }

    /// A new evaluation of the regex literal `self`: the same pattern, tree,
    /// signature and captures, in a payload of its own, so the result is a
    /// distinct code object from `self` and from every other evaluation (see
    /// [`Value::regex_identity`]). Every field is a shared handle, so this is
    /// one allocation. A non-regex value is returned unchanged.
    // Cost: O(1).
    pub fn fresh_regex_code_object(&self) -> Self {
        if let Some(closure) = self.0.regex_closure_payload() {
            return Value::RegexCaptured(Arc::new(closure.clone()));
        }
        match self.view() {
            // A bare-pattern payload (only ever decoded from a pre-payload
            // representation) becomes a code object of its own.
            ValueView::Regex(pattern) => {
                Value::regex_closure(Arc::clone(&pattern), None, None, None, None, None)
            }
            ValueView::RegexWithAdverbs(adverbs) => Value::regex_with_adverbs(adverbs.clone()),
            _ => self.clone(),
        }
    }

    /// The identity of a regex value (its payload's address while it is
    /// live), or `None` for a non-regex value. `===` and `.WHICH` compare
    /// regexes by it: a regex is a `Code` object, so two evaluations of the
    /// same literal are distinct while every alias of one value is the same.
    // Cost: O(1).
    pub fn regex_identity(&self) -> Option<usize> {
        self.0.regex_payload_addr()
    }

    /// The `.WHICH` id of a regex value: its payload's never-reused
    /// [`crate::value::RegexId`], or — for a plain synthesized `Regex`, which
    /// carries none — its payload address. `None` for a non-regex value.
    // Cost: O(1).
    pub fn regex_which_id(&self) -> Option<u64> {
        self.0
            .regex_payload_id()
            .or_else(|| self.regex_identity().map(|addr| addr as u64))
    }

    /// The parameters an anonymous regex declarator term declared, or `None`
    /// for every regex value that carries no signature.
    pub fn regex_signature(&self) -> Option<Arc<Vec<crate::ast::ParamDef>>> {
        self.0.regex_signature().cloned()
    }

    /// An owned, declaration-identity cache key for a regex value's
    /// materialized `Signature`.
    pub fn regex_signature_cache_key(&self) -> Option<crate::value::signature::RegexSignatureKey> {
        self.0.regex_signature_cache_key()
    }

    /// Attach parser-produced source provenance to a regex value while
    /// preserving its execution spelling and adverb payload. Plain regexes
    /// use the existing transparent closure-shaped representation; unlike a
    /// code closure, that representation carries no lexical scope. The
    /// pattern handle stays shared with `self`: it names the value, and a
    /// regex a parse-time `BEGIN` left is recognised by it
    /// (`rakuast::begin_left::is_left_regex`).
    pub fn with_regex_source_tree(&self, tree: crate::regex_tree::RegexTree) -> Self {
        match self.view() {
            ValueView::Regex(pattern) => {
                Value::RegexCaptured(Arc::new(crate::value::RegexClosure {
                    pattern: Arc::clone(&pattern),
                    scope: None,
                    source_tree: Some(Arc::new(tree)),
                    signature: self.regex_signature(),
                    topic: None,
                    declared_source: self.regex_declared_source_arc(),
                    id: Default::default(),
                    name: Default::default(),
                }))
            }
            ValueView::RegexWithAdverbs(adverbs) => {
                let mut adverbs = adverbs.clone();
                adverbs.source_tree = Some(Arc::new(tree));
                Value::regex_with_adverbs(adverbs)
            }
            _ => self.clone(),
        }
    }
    /// Clone a `RegexWithAdverbs` value with its `:pos(N)` anchor replaced by
    /// a freshly-evaluated runtime position (see `Expr::MatchRegexDynamicAdverbs`,
    /// for `m:p(EXPR)/.../` where `EXPR` is not a compile-time literal).
    /// A non-`RegexWithAdverbs` value is returned unchanged.
    pub fn with_regex_pos_value(&self, pos: Option<usize>) -> Self {
        match self.view() {
            ValueView::RegexWithAdverbs(adverbs) => {
                let mut adverbs = adverbs.clone();
                adverbs.pos_value = pos;
                Value::regex_with_adverbs(adverbs)
            }
            _ => self.clone(),
        }
    }

    /// Clone a `RegexWithAdverbs` value with its `:nth` argument set to
    /// `nth`, the value an `m:nth(EXPR)/.../` evaluated where it runs. A
    /// non-`RegexWithAdverbs` value is returned unchanged.
    // Cost: O(1) plus the clone of the adverb payload.
    pub fn with_regex_nth_value(&self, nth: Value) -> Self {
        match self.view() {
            ValueView::RegexWithAdverbs(adverbs) => {
                let mut adverbs = adverbs.clone();
                adverbs.nth = Some(nth);
                Value::regex_with_adverbs(adverbs)
            }
            _ => self.clone(),
        }
    }

    /// Clone a `RegexWithAdverbs` value with its `:x` argument set to
    /// `repeat`. See [`Value::with_regex_nth_value`].
    // Cost: O(1) plus the clone of the adverb payload.
    pub fn with_regex_repeat_value(&self, repeat: Value) -> Self {
        match self.view() {
            ValueView::RegexWithAdverbs(adverbs) => {
                let mut adverbs = adverbs.clone();
                adverbs.repeat = Some(repeat);
                Value::regex_with_adverbs(adverbs)
            }
            _ => self.clone(),
        }
    }

    /// Clone a `RegexWithAdverbs` value with its `:continue(N)` search-from
    /// position replaced by a freshly-evaluated runtime position. See
    /// [`Value::with_regex_pos_value`].
    pub fn with_regex_continue_value(&self, pos: Option<usize>) -> Self {
        match self.view() {
            ValueView::RegexWithAdverbs(adverbs) => {
                let mut adverbs = adverbs.clone();
                adverbs.continue_value = pos;
                Value::regex_with_adverbs(adverbs)
            }
            _ => self.clone(),
        }
    }

    /// The defining scope this regex closed over, or `None` for a regex that
    /// captured nothing (and for every non-regex value).
    pub fn regex_closure_scope(&self) -> Option<Arc<ValueMap>> {
        if let Some(scope) = self.0.regex_closure_scope() {
            return Some(scope.clone());
        }
        match self.view() {
            ValueView::RegexWithAdverbs(a) => a.captured.clone(),
            // A `&NAME` reference to a `token`/`rule`/`regex` points at the
            // declaration's own closure-captured regex (#8680): it closes
            // over the same scope the declaration did (#11292).
            ValueView::Routine {
                captured_regex: Some(r),
                ..
            } => r.regex_closure_scope(),
            _ => None,
        }
    }

    /// The defining scope's `$_` a regex literal captured (see
    /// [`crate::value::RegexClosure::topic`]), or `None`.
    pub fn regex_captured_topic(&self) -> Option<Value> {
        if let Some(topic) = self.0.regex_captured_topic() {
            return Some(topic.clone());
        }
        match self.view() {
            ValueView::RegexWithAdverbs(a) => a.topic.clone(),
            ValueView::Routine {
                captured_regex: Some(r),
                ..
            } => r.regex_captured_topic(),
            _ => None,
        }
    }

    /// Whether this is one of the shapes a `Regex` takes: an anonymous
    /// `/.../`, one carrying adverbs, or a named `regex`/`token`/`rule`.
    // Cost: O(1).
    pub fn is_regex_shape(&self) -> bool {
        // A lazy `Match`, the usual answer of a `~~ /.../`, is none, and the
        // view below would build its captures to say so.
        if self.is_lazy_match_value() {
            return false;
        }
        matches!(
            self.view(),
            ValueView::Regex(_)
                | ValueView::RegexWithAdverbs(_)
                | ValueView::Routine { is_regex: true, .. }
        )
    }

    /// The regex under the roles mixed into it (`/a/ but R`, `&r does R`), or
    /// the value itself when it is no such regex. Code that matches with a
    /// regex reads it through this: the roles change what the object answers,
    /// not what it matches.
    // Cost: O(d), d = nested mixins (one in practice).
    pub fn without_regex_roles(self) -> Value {
        let inner = match self.view() {
            ValueView::Mixin(inner, _) => inner.as_ref().clone().without_regex_roles(),
            _ => return self,
        };
        if inner.is_regex_shape() { inner } else { self }
    }

    /// Source-level provenance carried by a parser-created regex value, or
    /// `None` for synthesized/legacy values without a structural tree.
    pub fn regex_source_tree(&self) -> Option<&crate::regex_tree::RegexTree> {
        if let Some(tree) = self.0.regex_source_tree() {
            return Some(tree);
        }
        match self.view() {
            ValueView::RegexWithAdverbs(a) => a.source_tree.as_deref(),
            _ => None,
        }
    }

    /// [`Value::regex_source_tree`] as a shared handle, for building another
    /// regex value over the same tree without copying it.
    // Cost: O(1).
    pub fn regex_source_tree_arc(&self) -> Option<Arc<crate::regex_tree::RegexTree>> {
        if let Some(tree) = self.0.regex_source_tree() {
            return Some(Arc::clone(tree));
        }
        match self.view() {
            ValueView::RegexWithAdverbs(a) => a.source_tree.clone(),
            _ => None,
        }
    }
    pub fn rakuast(node: Box<crate::rakuast::RakuAstNode>) -> Self {
        Value::RakuAst(Arc::from(node))
    }

    /// The in-place child appenders of the RakuAST model:
    /// `StatementList.add-statement` / `.unshift-statement` and
    /// `ArgList.push`. They mutate the node shared by every holder, as
    /// rakudo's do. `None` when `method` is not one of them or the invocant is
    /// not a RakuAST node.
    // Cost: O(1) to append; O(n) to prepend, n = statements in the list.
    pub fn rakuast_add_child(
        &self,
        method: &str,
        child: Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if let ValueView::Instance { attributes, .. } = self.view()
            && let Some(base) = attributes.rakuast_base()
        {
            return base.rakuast_add_child(method, child);
        }
        use crate::rakuast::RakuAstClass;
        let (class, owner, front) = match method {
            "add-statement" => (RakuAstClass::StatementList, "RakuAST::StatementList", false),
            "unshift-statement" => (RakuAstClass::StatementList, "RakuAST::StatementList", true),
            // A Pod block put after the statements (`$=pod` and `.DEPARSE`
            // see it; it is not a code statement).
            "add-doc-block" => (RakuAstClass::StatementList, "RakuAST::StatementList", false),
            "push" => (RakuAstClass::ArgList, "RakuAST::ArgList", false),
            "unshift" => (RakuAstClass::ArgList, "RakuAST::ArgList", true),
            _ => return None,
        };
        self.0.with_rakuast_inplace(|node| {
            if node.class != class {
                return Err(RuntimeError::new(format!(
                    "{method} is only available on {owner}"
                )));
            }
            let is_node = match child.view() {
                ValueView::RakuAst(_) => true,
                ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::RakuAst(_)),
                _ => false,
            };
            if !is_node {
                return Err(RuntimeError::new(format!(
                    "{owner}.{method} expects a RakuAST node"
                )));
            }
            let field = crate::rakuast::RakuAstField {
                name: None,
                value: crate::rakuast::RakuAstFieldValue::Node(crate::rakuast::Item::from(
                    child.clone(),
                )),
            };
            if front {
                node.fields.insert(0, field);
            } else {
                node.fields.push(field);
            }
            Ok(child)
        })
    }
    /// Replace this RakuAST node, in place, with `node`: every holder of the
    /// node sees the replacement, as a rakudo node mutated by its own methods
    /// is seen by every holder. `false` when this is not a RakuAST node.
    // Cost: O(1).
    pub fn replace_rakuast_node(&self, node: crate::rakuast::RakuAstNode) -> bool {
        self.0.with_rakuast_inplace(|held| *held = node).is_some()
    }
    /// The routine `meta-object` memoized on this RakuAST node, if any.
    // Cost: O(1).
    pub fn rakuast_memo_meta_object(&self) -> Option<Value> {
        match self.view() {
            ValueView::RakuAst(node) => node.origin.4.clone().map(|i| i.to_value()),
            _ => None,
        }
    }

    /// Memoize `meta_object` on this RakuAST node, shared by every holder of
    /// the node (rakudo keeps a node's meta-object on the node).
    // Cost: O(1).
    pub fn set_rakuast_memo_meta_object(&self, meta_object: Value) {
        self.0.with_rakuast_inplace(|node| {
            node.origin.4 = Some(crate::rakuast::Item::from(meta_object))
        });
    }

    /// The in-place field setters of the RakuAST model:
    /// `CompUnit.replace-statement-list($statement-list)` and
    /// `Statement::Expression.set-expression($expression)`. They mutate the
    /// node shared by every holder, as rakudo's do. `None` when `method` is
    /// not one of them or the invocant is not a RakuAST node.
    // Cost: O(f), f = fields of the node (a handful).
    pub fn rakuast_set_field(
        &self,
        method: &str,
        value: Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if let ValueView::Instance { attributes, .. } = self.view()
            && let Some(base) = attributes.rakuast_base()
        {
            return base.rakuast_set_field(method, value);
        }
        use crate::rakuast::RakuAstClass;
        let (class, field, owner) = match method {
            "replace-statement-list" => (
                RakuAstClass::CompUnit,
                "statement-list",
                "RakuAST::CompUnit",
            ),
            "set-expression" => (
                RakuAstClass::StatementExpression,
                "expression",
                "RakuAST::Statement::Expression",
            ),
            _ => return None,
        };
        self.0.with_rakuast_inplace(|node| {
            if node.class != class {
                return Err(RuntimeError::new(format!(
                    "{method} is only available on {owner}"
                )));
            }
            let accepted = match value.view() {
                ValueView::RakuAst(n) => {
                    class != RakuAstClass::CompUnit || n.class == RakuAstClass::StatementList
                }
                ValueView::Mixin(inner, _) => {
                    class != RakuAstClass::CompUnit && matches!(inner.view(), ValueView::RakuAst(_))
                }
                _ => false,
            };
            if !accepted {
                return Err(RuntimeError::new(format!(
                    "{owner}.{method} expects a RakuAST node"
                )));
            }
            let new_value =
                crate::rakuast::RakuAstFieldValue::Node(crate::rakuast::Item::from(value.clone()));
            match node.fields.iter_mut().find(|f| f.name == Some(field)) {
                Some(slot) => slot.value = new_value,
                None => node.fields.insert(
                    0,
                    crate::rakuast::RakuAstField {
                        name: Some(field),
                        value: new_value,
                    },
                ),
            }
            Ok(value)
        })
    }
    pub fn mixin(inner: Value, overrides: ValueMap) -> Self {
        Self::mixin_with_state(inner, overrides.into())
    }

    pub fn mixin_with_state(inner: Value, overrides: crate::value::MixinOverrides) -> Self {
        overrides.seed_missing_attributes();
        Value::Mixin(Arc::new(inner), crate::gc::Gc::new(overrides))
    }
    pub fn generic_range(start: Value, end: Value, excl_start: bool, excl_end: bool) -> Self {
        Value::from_repr(ValueRepr::GenericRange {
            start: Arc::new(start),
            end: Arc::new(end),
            written: None,
            excl_start,
            excl_end,
        })
    }
    pub fn array(items: Vec<Value>) -> Self {
        Value::Array(crate::gc::Gc::new(ArrayData::new(items)), ArrayKind::List)
    }
    /// A `List` a comma list builds: its storage is a raw `VMArray`, as
    /// Rakudo's `infix:<,>` makes it (ADR-12700 §3.2), where a `List` built
    /// any other way ([`Self::array`]) reifies through an `IterationBuffer`.
    // Cost: O(1) beyond moving `items`.
    pub fn comma_list(items: Vec<Value>) -> Self {
        let mut data = ArrayData::new(items);
        data.reified = ReifiedKind::CommaList;
        Value::Array(crate::gc::Gc::new(data), ArrayKind::List)
    }
    /// Create a Capture value. Boxes the positional/named payloads (the variant
    /// stores them behind `Box` to keep `Value` small).
    pub fn capture(positional: Vec<Value>, named: ValueMap) -> Self {
        Value::from_repr(ValueRepr::Capture {
            positional: Box::new(positional),
            named: Box::new(named),
        })
    }
    /// A named variable reference (see `ValueRepr::VarRef`): the value `value`
    /// tagged with the name of the variable it was read from, so the binder can
    /// alias the caller's container for an `is rw` / `is raw` / `:=` target.
    pub fn varref(name: Symbol, value: Value, index: Option<u32>) -> Self {
        Self::varref_slotted(name, value, index, None)
    }
    /// [`Value::varref`] with the emitting frame's local slot recorded, so
    /// consumers that box the source variable into a shared cell
    /// (`capture_var_cell_inner`) target the binding that was actually in
    /// scope rather than a same-named shadow slot.
    pub fn varref_slotted(
        name: Symbol,
        value: Value,
        index: Option<u32>,
        slot: Option<u32>,
    ) -> Self {
        Value::from_repr(ValueRepr::VarRef {
            name,
            value: Box::new(value),
            index,
            slot,
            declared: super::VarRefDeclared::Unresolved,
        })
    }
    /// The `slot` recorded on a `ValueRepr::VarRef`, or `None`.
    pub fn varref_slot(&self) -> Option<u32> {
        self.0.varref_slot()
    }
    /// The `(name, value, index)` of a `ValueRepr::VarRef`, or `None`.
    /// Tag-probe gated: runs once per bound parameter, and a `view()` on a
    /// lazy Match would materialize it just to see it is not a VarRef.
    #[inline]
    pub fn as_varref(&self) -> Option<(Symbol, &Value, Option<u32>)> {
        if !self.0.is_varref() {
            return None;
        }
        match self.view() {
            ValueView::VarRef { name, value, index } => Some((name, value, index)),
            _ => None,
        }
    }
    /// Is this a `ValueRepr::VarRef` (the container wrapper a call site puts
    /// around a plain-variable argument so an `is rw` parameter can bind it)?
    /// A tag probe only — no `view()`, so it is free to ask on a hot path.
    pub fn is_varref(&self) -> bool {
        self.0.is_varref()
    }
    /// Whether this argument hands a junction to the call: the junction
    /// itself, or a variable that holds one. The fast call lanes ask, because
    /// only the general path autothreads.
    // Cost: O(1).
    #[inline]
    pub fn passes_junction(&self) -> bool {
        if self.is_junction_value() {
            return true;
        }
        if !(self.is_varref() || self.is_container_ref()) {
            return false;
        }
        let held = self.unwrap_varref();
        held.is_junction_value()
            || held.is_container_ref() && held.with_deref(Value::is_junction_value)
    }
    /// The value a `ValueRepr::VarRef` wraps, or `self` when it is not one.
    /// The binder strips the wrapper here once it has taken the name it needs.
    #[inline]
    pub fn unwrap_varref(&self) -> &Value {
        if !self.0.is_varref() {
            return self;
        }
        match self.view() {
            ValueView::VarRef { value, .. } => value,
            _ => self,
        }
    }
    /// Create a big `Rat` value. The numerator/denominator are boxed (the
    /// variant stores them behind `Box` to keep `Value` small).
    pub fn bigrat(num: NumBigInt, den: NumBigInt) -> Self {
        Value::BigRat(Box::new(num), Box::new(den), false)
    }
    /// Create a big `FatRat` value (unlimited precision). Differs from
    /// [`Value::bigrat`] only in the FatRat flag, which drives display,
    /// `.^name`, `.raku`, `.WHICH`, and eqv.
    pub fn bigfatrat(num: NumBigInt, den: NumBigInt) -> Self {
        Value::BigRat(Box::new(num), Box::new(den), true)
    }
    /// True iff this is a big-integer-backed rational carrying the FatRat flag.
    #[inline]
    pub fn is_bigfatrat(&self) -> bool {
        self.0.is_bigfatrat()
    }
    /// The HOW (meta-object) of a `CustomType` or `CustomTypeInstance`, if this
    /// is one. Centralizes access now that both are boxed payloads.
    pub fn custom_how(&self) -> Option<&Value> {
        match self.view() {
            ValueView::CustomType(d) => Some(&d.how),
            ValueView::CustomTypeInstance(d) => Some(&d.how),
            _ => None,
        }
    }
    /// The REPR name of a `CustomType` or `CustomTypeInstance`, if this is one.
    pub fn custom_repr(&self) -> Option<&str> {
        match self.view() {
            ValueView::CustomType(d) => Some(&d.repr),
            ValueView::CustomTypeInstance(d) => Some(&d.repr),
            _ => None,
        }
    }
    /// Create a CustomType value (boxed payload).
    pub fn custom_type(how: Box<Value>, repr: String, name: Symbol, id: u64) -> Self {
        Value::CustomType(Box::new(CustomTypeData {
            how,
            repr,
            name,
            id,
        }))
    }
    /// Create a Uni value (boxed payload) from the string it spells.
    pub fn uni(form: String, text: String) -> Self {
        Value::uni_from_codepoints(form, text.chars().map(|c| c as u32))
    }
    /// Create a Uni value directly from its codepoints — the stored form.
    pub fn uni_from_codepoints(
        form: impl Into<std::borrow::Cow<'static, str>>,
        codes: impl IntoIterator<Item = u32>,
    ) -> Self {
        Value(super::nanbox::NanBox::from_uni(UniData::new(
            form,
            codes.into_iter().collect(),
        )))
    }
    /// Create a CustomTypeInstance value (boxed payload).
    pub fn custom_type_instance(
        type_id: u64,
        how: Box<Value>,
        repr: String,
        type_name: Symbol,
        attributes: Arc<ValueMap>,
        id: u64,
    ) -> Self {
        Value::CustomTypeInstance(Box::new(CustomTypeInstanceData {
            type_id,
            how,
            repr,
            type_name,
            attributes,
            id,
        }))
    }
    /// Create a true Array value (from [...] literals).
    pub fn real_array(items: Vec<Value>) -> Self {
        Value::Array(crate::gc::Gc::new(ArrayData::new(items)), ArrayKind::Array)
    }
    /// An nqp VMArray of element kind `kind` (`nqp::list_i` and its twins,
    /// #9235): a raw VMArray (ADR-12666) that remembers what its growth slots
    /// hold.
    pub fn nqp_typed_list(items: Vec<Value>, kind: NqpElemKind) -> Self {
        let mut data = ArrayData::new(items);
        data.nqp_elem = kind;
        Value::vm_array_from_gc(crate::gc::Gc::new(data))
    }
    /// Fresh empty Array tagged with the "element" container-descriptor name —
    /// what an unsupplied `@`-param binds (rakudo: `@kh.VAR.name` is
    /// "element" there, and Text::CSV's `method CSV` gates on it).
    pub fn element_descriptor_array() -> Self {
        let mut data = ArrayData::new(Vec::new());
        data.descriptor_name = Some("element".into());
        Value::Array(crate::gc::Gc::new(data), ArrayKind::Array)
    }
    /// Fresh empty Hash tagged with the "element" container-descriptor name —
    /// the `%`-param twin of [`Value::element_descriptor_array`].
    pub fn element_descriptor_hash() -> Self {
        let mut data = HashData::new(ValueMap::default());
        data.descriptor_name = Some("element".into());
        Value::hash(data)
    }
    /// Stamp `name` as this container's descriptor name (rakudo: a `my @x`
    /// declaration names the fresh container "@x", and `.VAR.name` then
    /// reports it through any pass-by-binding chain — a slurpy re-flatten, a
    /// named-arg forward). No-op for non-container values. Overwrites: a
    /// declaration's container is fresh (Raku `=` copy semantics), so any
    /// name it carries is inherited COW state from the assignment source.
    pub fn stamp_descriptor_name(&mut self, name: &str) {
        if self
            .with_array_mut(|gc, _| {
                let data = crate::value::gc_data_mut(gc);
                if data.descriptor_name.as_deref() != Some(name) {
                    data.descriptor_name = Some(name.into());
                }
            })
            .is_none()
        {
            self.with_hash_mut(|gc| {
                let data = crate::value::gc_data_mut(gc);
                if data.descriptor_name.as_deref() != Some(name) {
                    data.descriptor_name = Some(name.into());
                }
            });
        }
    }
    /// Name an attribute's `@`/`%` container after the attribute (`@!a`) when
    /// it is passed to a parameter and carries no descriptor name yet: rakudo's
    /// attribute container is named by its attribute, so `f(@!a)`'s
    /// `@kh.VAR.name` reports "@!a". `source` is the argument's variable name;
    /// any other source (a `my` variable, which its declaration already named,
    /// or a literal / param / `:=`-bound container, which rakudo reports as
    /// "element") leaves the container as it is.
    // TODO: name the container where the attribute is initialized, as `my` and
    // `state` declarations do; attributes reach storage through several
    // construction paths (defaults, `.new` args, `BUILD`), so the name is
    // supplied at the first pass-by-binding instead.
    // Cost: O(1).
    pub fn name_attribute_container(&mut self, source: Option<&str>) {
        let Some(source) =
            source.filter(|s| s.starts_with(['@', '%']) && s[1..].starts_with(['!', '.']))
        else {
            return;
        };
        let unnamed = match self.view() {
            ValueView::Array(data, _) => data.descriptor_name.is_none(),
            ValueView::Hash(data) => data.descriptor_name.is_none(),
            _ => false,
        };
        if unnamed {
            self.stamp_descriptor_name(&format!("{}!{}", &source[..1], &source[2..]));
        }
    }
    /// Create a true Array value with a single explicitly-assigned index
    /// recorded in the embedded `initialized` set (used when autovivifying a
    /// missing variable via `@a[i] = …`, so the autovivification gaps below `i`
    /// are recognized as holes by `:exists`/`:k`/`:p`).
    pub fn real_array_initialized_at(items: Vec<Value>, idx: usize) -> Self {
        let mut data = ArrayData::new(items);
        let mut set = rustc_hash::FxHashSet::default();
        set.insert(idx);
        data.initialized = Some(set);
        Value::Array(crate::gc::Gc::new(data), ArrayKind::Array)
    }
    /// Create a true (non-shaped) Array value whose slots are all
    /// *unassigned* -- the multidim-autoviv counterpart of
    /// [`Value::real_array_initialized_at`], used when a nested `@a[i;j] = …`
    /// write autovivifies a fresh row: every gap-marker slot is a hole
    /// (`ArrayData::hole_at`, ADR-0049 §1.6/§4 slice 5) until a later write
    /// marks its index, same convention as [`Value::shaped_array_unassigned`]
    /// but for `ArrayKind::Array` rather than `ArrayKind::Shaped`.
    pub fn real_array_unassigned(items: Vec<Value>) -> Self {
        let mut data = ArrayData::new(items);
        data.initialized = Some(rustc_hash::FxHashSet::default());
        Value::Array(crate::gc::Gc::new(data), ArrayKind::Array)
    }
    /// Create a shaped (multidimensional) Array value.
    pub fn shaped_array(items: Vec<Value>) -> Self {
        Value::Array(crate::gc::Gc::new(ArrayData::new(items)), ArrayKind::Shaped)
    }
    /// Create a shaped Array whose slots are all *unassigned*: the declaration
    /// pre-fills them with the element type object, but raku still reports
    /// `my @a[3]; @a[0]:exists` as `False` until something is written there.
    /// An empty `initialized` set says "every gap marker is a hole", where the
    /// `None` of [`Value::shaped_array`] means "bulk-constructed, no gaps".
    pub fn shaped_array_unassigned(items: Vec<Value>) -> Self {
        let mut data = ArrayData::new(items);
        data.initialized = Some(rustc_hash::FxHashSet::default());
        Value::Array(crate::gc::Gc::new(data), ArrayKind::Shaped)
    }
    /// Rebuild an array's backing data with new elements, keeping ONLY the
    /// `initialized` set of `like`. Deliberately narrower than
    /// [`Value::array_arc`]: a typed-element coercion rebuilds every row
    /// of a shaped array, and carrying `shape` down onto the rebuilt rows makes
    /// each row look like a shaped array of its own, which routes every element
    /// write through the multidimensional slow path (measured ~45x on the 100M-cell
    /// `roast/integration/deep-recursion-initing-native-array.t`).
    pub fn array_data_keeping_initialized(
        like: &ArrayData,
        items: Vec<Value>,
    ) -> crate::gc::Gc<ArrayData> {
        let mut data = ArrayData::new(items);
        data.initialized = like.initialized.clone();
        crate::gc::Gc::new(data)
    }
    /// Rebuild the backing data of a WHOLE array (not one of its rows) with new
    /// elements: its `shape` stays, since a typed-element coercion keeps the
    /// array's structure, and so does its `initialized` set when
    /// `keep_initialized` (a non-native element type, whose unset cells are
    /// type-object gaps). Losing the shape made a typed shaped array
    /// (`my int @a[2;2]`) stop answering `.list` / `.List` (#14243). Rows are
    /// rebuilt with [`Value::array_data_keeping_initialized`], which leaves the
    /// shape off on purpose.
    // Cost: O(n), n = elements (the vector move), plus the `initialized` clone.
    pub fn array_data_coerced_whole(
        like: &ArrayData,
        items: Vec<Value>,
        keep_initialized: bool,
    ) -> crate::gc::Gc<ArrayData> {
        let mut data = ArrayData::new(items);
        if keep_initialized {
            data.initialized = like.initialized.clone();
        }
        data.shape = like.shape.clone();
        // The elements still to come from a lazy source stay the array's:
        // coercing the reified prefix must not drop them (ADR-19760).
        data.lazy_tail = like.lazy_tail.clone();
        crate::gc::Gc::new(data)
    }
    /// Build an `crate::gc::Gc<ArrayData>` from a plain element vector.
    pub fn array_arc(items: Vec<Value>) -> crate::gc::Gc<ArrayData> {
        crate::gc::Gc::new(ArrayData::new(items))
    }
    /// Construct a `Value::Hash`. Accepts either a bare `HashMap` (fresh hash)
    /// or a `HashData` (a cloned/rebuilt hash whose container metadata is then
    /// preserved) via `Into<HashData>`.
    ///
    /// ADR-0040 slice 4: this is the *store* every hash passes through, so it is
    /// where a stored aggregate is itemized. The compiler/VM assignment paths
    /// itemize on their own way in, so for them the scan below is a no-op; what
    /// this catches is the ~160 native Rust construction sites (Pod `.config`,
    /// `gethost(…)<addrs>`, `Proc`-shaped hashes, …) that build a `HashData`
    /// directly and used to bypass every hook, leaving `%h<k>` disagreeing with
    /// `.values`/`.pairs`/`.kv`/iteration about the same value.
    ///
    /// Scan-then-rebuild-only-if-needed, exactly as
    /// `itemize_real_array_elements` does for the array half (ADR-0040 §5.2):
    /// the scan is a cheap discriminant test per value, and a hash of plain
    /// scalars — the overwhelmingly common case — is never touched.
    pub fn hash(map: impl Into<HashData>) -> Self {
        let mut data: HashData = map.into();
        // A hash that has declared its values are not element containers keeps
        // them bare through every later rebuild (copy-on-write, metadata
        // re-tagging, `set_hash_original_keys`), which all route back here.
        if !data.bare_values {
            for v in data.map.values_mut() {
                // An itemized Array is what an element holds already.
                if matches!(v.view(), ValueView::Array(_, kind) if kind.is_itemized()) {
                    continue;
                }
                *v = std::mem::replace(v, Value::NIL).itemize_for_hash_element();
            }
        }
        Value::from_repr(ValueRepr::Hash(Gc::new(data), false))
    }

    /// Construct a `Value::Hash` whose values are *not* element containers, so
    /// [`Value::hash`]'s ADR-0040 itemization is skipped.
    ///
    /// mutsu represents several associative things that are not a Raku `Hash`
    /// with the same `Value::Hash` repr, and raku says their values are bare:
    ///
    /// - a `Map` — `my %h = a => [1,2]; %h.Map<a>.raku` is `[1, 2]`, and that
    ///   is what makes `Foo.new(|%args.Map)` bind `@.a` element-wise;
    /// - a `Match`'s capture map — `$/.hash<x>.VAR.^name` is `Array`;
    /// - a slurpy `*%h` parameter's hash — `sub f(*%h) {…}; f(a => ("x","y"))`
    ///   sees `%h<a>.VAR.^name` as `List`, because the values are bound from
    ///   the call's capture rather than assigned into fresh containers.
    ///
    /// Use [`Value::hash`] for everything a Raku program would call a `Hash`.
    pub fn hash_bare_values(map: impl Into<HashData>) -> Self {
        let mut data: HashData = map.into();
        data.bare_values = true;
        Value::from_repr(ValueRepr::Hash(Gc::new(data), false))
    }

    /// Whether this is a Set, a Bag or a Mix, mutable or not. None of them is
    /// `Iterable`: an operator that reads lists takes one as a single item.
    // Cost: O(1).
    pub fn is_quanthash(&self) -> bool {
        matches!(
            self.view(),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        )
    }

    /// True when this value is a `$`-scalar-itemized hash (`$(%h)` / `.item` /
    /// `my $h = %x`). The per-holder itemization flag lives on the `Value::Hash`
    /// variant, not in the shared `HashData`, so two holders of the same hash
    /// data can differ in itemization (`%x.raku` → `{...}`, `my $h = %x;
    /// $h.raku` → `${...}`).
    /// The per-holder itemization flag is representation state that
    /// `ValueView` hides; this reads the kind tag inside the seam.
    pub fn hash_is_itemized(&self) -> bool {
        self.0.is_hash_itemized()
    }

    /// Whether this is a `Hash` nobody else holds and that carries nothing but
    /// its entries (and their original keys): no element, key or declared type,
    /// default, name or role. Assigning such a value to an untyped `%` variable
    /// need not build the hash again.
    // Cost: O(1).
    pub fn is_sole_plain_hash(&self) -> bool {
        let ValueView::Hash(data) = self.view() else {
            return false;
        };
        !self.hash_is_itemized()
            && data.strong_count() == 1
            && data.value_type.is_none()
            && data.key_type.is_none()
            && data.declared_type.is_none()
            && data.default.is_none()
            && data.descriptor_name.is_none()
            && !data.bare_values
            && !data.storage_cells
            && !data.pseudo_stash_6e
            && !data.composition.is_composed()
    }

    /// Whether this is an immutable `Map` — a hash whose `declared_type` says
    /// `Map`, however it was built (`Map.new(...)`, `my %h is Map`, a `Capture`'s
    /// `.hash`). Sees through a `$`-scalar wrapper, because `my $m = Map.new(...)`
    /// itemizes and every mutation route should refuse the same either way.
    ///
    /// raku permits no removal from a Map at all, so this is the one predicate
    /// the delete paths consult; the assign side reaches the same conclusion
    /// from the container's `declared_type` metadata.
    pub fn is_immutable_map(&self) -> bool {
        match self.view() {
            ValueView::Hash(h) => h.declared_type.as_deref() == Some("Map"),
            ValueView::Scalar(inner) => inner.is_immutable_map(),
            _ => false,
        }
    }

    /// Return this value with its hash itemization flag set to `itemized`,
    /// preserving the SAME `HashData` `Gc` (so `=`-shared mutation still tracks).
    /// A non-hash value is returned unchanged.
    pub fn with_hash_itemized(self, itemized: bool) -> Self {
        match self.into_repr() {
            ValueRepr::Hash(gc, _) => Value::Hash(gc, itemized),
            other => Value::from_repr(other),
        }
    }

    /// True when this value is a `$`-scalar-itemized `Slip` (`my $x =
    /// slip(5, 6)`, `$(slip(5, 6))`, `.item`). Like the hash flag above, the
    /// itemization is per-holder representation state that `ValueView` hides,
    /// so a `Slip` stays a `Slip` to every consumer and keeps flattening —
    /// only `.raku` observes this, rendering `$(slip(5, 6))`. `Slip` has no
    /// itemized *representation* of its own (unlike `Array`'s `ItemList`),
    /// and it must NOT take the `Scalar`-wrapper route `Range` takes, because
    /// a `Scalar` wrapper is exactly the "stop flattening" marker.
    pub fn slip_is_itemized(&self) -> bool {
        self.0.is_slip_itemized()
    }

    /// Return this value with its slip itemization flag set to `itemized`,
    /// preserving the SAME element `Arc`. A non-slip value is unchanged.
    pub fn with_slip_itemized(self, itemized: bool) -> Self {
        match self.into_repr() {
            ValueRepr::Slip(items, _) => Value::Slip(items, itemized),
            ValueRepr::SlipShared(data, _) => {
                Value::from_repr(ValueRepr::SlipShared(data, itemized))
            }
            other => Value::from_repr(other),
        }
    }

    /// Whether this is a `$`-held instance of an `Iterable` class: one item in
    /// list context, where the bare instance iterates (#23220). Per-holder, like
    /// [`Self::hash_is_itemized`].
    // Cost: O(1).
    pub fn instance_is_itemized(&self) -> bool {
        self.0.is_instance_itemized()
    }

    /// Whether this is an instance that iterates in list context, so that
    /// [`Self::with_instance_itemized`] can mark it as one item.
    // Cost: O(1).
    pub fn is_iterable_instance(&self) -> bool {
        self.0.is_iterable_instance()
    }

    /// The list an object of an `Array` or `List` subclass holds, in a `$`
    /// container or not. `None` for any other value.
    // Cost: O(1).
    pub fn list_subclass_storage(&self) -> Option<Value> {
        if !self.is_iterable_instance() {
            return None;
        }
        let ValueView::Instance { attributes, .. } = self.view() else {
            return None;
        };
        let storage = attributes
            .as_map()
            .get(crate::symbol::wk::array_storage())?
            .deref_container();
        Some(storage.deitemize_element())
    }

    /// Return this value with its instance itemization flag set to `itemized`,
    /// over the same object. Any value but an iterable instance is unchanged.
    // Cost: O(1).
    pub fn with_instance_itemized(self, itemized: bool) -> Self {
        if itemized == self.instance_is_itemized() || !self.is_iterable_instance() {
            return self;
        }
        match self.into_repr() {
            ValueRepr::Instance { attributes, .. } if itemized => {
                Value(super::nanbox::NanBox::from_itemized_instance(attributes))
            }
            other => Value::from_repr(other),
        }
    }

    /// This object as the same holder keeps it: `$`-held when `held`, the
    /// value the holder had before a write rebuilt it, was.
    // Cost: O(1).
    pub fn with_itemization_of(self, held: &Value) -> Self {
        if held.instance_is_itemized() {
            self.with_instance_itemized(true)
        } else {
            self
        }
    }

    /// Build a `Gc<HashData>` from a map or `HashData`. Lets call sites that
    /// constructed `Value::Hash(crate::gc::Gc::new(x))` keep their shape as
    /// `Value::Hash(Value::hash_arc(x))` while the variant moved to `HashData`.
    pub fn hash_arc(map: impl Into<HashData>) -> Gc<HashData> {
        Gc::new(map.into())
    }

    /// What `$(value)`, `item(value)` and `value.item` answer: the value in a
    /// Scalar of its own. `Nil` assigned to a Scalar leaves its default, `Any`.
    // Cost: O(1), as `item`.
    pub fn item_of(value: &Value) -> Value {
        if value.is_nil() {
            return Value::package(crate::symbol::wk::any());
        }
        value.clone().item()
    }

    /// Coerce a value into item context (`.item` method).
    /// Arrays get their kind itemized, hashes get their itemization flag set
    /// (mirroring `ArrayKind` — the value stays a `Value::Hash` so it never
    /// leaks a wrapper to value operations), other values get wrapped in Scalar.
    pub fn item(self) -> Self {
        // A code object is one item already, and a `Scalar` wrapper around it
        // hides it from a call: `my $c = item({ 42 }); $c()` (RakuAST
        // `Block.meta-object` is built as an `item(...)` call, #17243).
        if self.0.is_sub() {
            return self;
        }
        // A `Seq` records its `$` container on the handle, as a `$s = SEQ`
        // store does, not as a `Scalar` wrapper: the value stays a `Seq` to
        // every reader, so an unpulled one is still pulled when it is read,
        // and retagging pulls nothing (`$s.item;` leaves the iterator alone,
        // ADR-21448 D3).
        if let ValueView::Seq(body) = self.view() {
            return match body.view() {
                SeqView::ItemList | SeqView::ItemSeq => self,
                SeqView::List => Value::seq_body(body.as_item_list_view()),
                SeqView::Seq => Value::seq_body(body.as_item_seq_view()),
            };
        }
        match self.into_repr() {
            ValueRepr::Array(items, kind) => Value::Array(items, kind.itemize()),
            // A raw VM collection has no itemized form: Rakudo keeps the same
            // raw object in a `$` container (ADR-12666).
            raw @ (ValueRepr::VmArray(_) | ValueRepr::VmHash(_) | ValueRepr::VmIterBuf(_)) => {
                Value::from_repr(raw)
            }
            // Itemization is a Value-level flag now, so `.item` keeps the SAME
            // `HashData` `Gc` (no copy-on-write, so `.WHICH` identity and
            // `=`-shared mutation are preserved).
            ValueRepr::Hash(h, _) => Value::Hash(h, true),
            // A Slip records the container as a second kind tag over the same
            // element `Arc` for the same reason, and specifically NOT as the
            // `Scalar` wrapper the fallback arm below applies: a `$`-held Slip
            // still flattens (`my $x = slip(5, 6); (1, $x, 2).elems` is 4),
            // while a `Scalar` wrapper means exactly "stop flattening".
            ValueRepr::Slip(items, _) => Value::Slip(items, true),
            ValueRepr::SlipShared(data, _) => Value::from_repr(ValueRepr::SlipShared(data, true)),
            // An object of a list or hash class records the container itself.
            repr @ ValueRepr::Instance { .. }
                if Value::from_repr(repr.clone()).is_iterable_instance() =>
            {
                Value::from_repr(repr).with_instance_itemized(true)
            }
            // Any other aggregate (Range, LazyList, Set/Bag/Mix, ...) is wrapped
            // in a `Scalar` container so it becomes a single non-flattening
            // element in list context (mirrors the `.item` method form in
            // `dispatch_core_math.rs` — `for item(1..3)` must see ONE element).
            other => Value::scalar(Value::from_repr(other)),
        }
    }

    /// ADR-0040: itemize a value about to be stored into a real `Array`/
    /// `Hash` element, for the value kinds whose "one-item-ness" is actually
    /// observable there — `Array`, `List` (both the `ValueView::Array`
    /// variant, discriminated by `ArrayKind`), `Hash`, `Seq`, and every
    /// `Range` shape. Every other kind (`Int`, `Str`, `Pair`, `Set`, `Bag`,
    /// `Mix`, `Nil`, `Bool`, instances, …) is returned unchanged.
    ///
    /// `Value::item()` itself would ALSO wrap those other kinds in a
    /// `Scalar` box — behaviorally a no-op (the renderer/flattening
    /// chokepoints already treat a Scalar-wrapped scalar identically to the
    /// bare value: `docs/adr/0040-array-hash-elements-are-itemized-at-the-store.md`
    /// §1.4/§2), but calling it unconditionally on every stored element
    /// would heap-allocate a `Box` for every plain `Int`/`Str` array/hash
    /// element — a real cost on this hot per-element store path. Gating on
    /// kind here keeps the fix to the value kinds the ADR actually measured.
    pub fn itemize_for_element_store(self) -> Value {
        match self.view() {
            // A `Seq` records its `$`/element container on the HANDLE (a
            // second `SeqView` tag over the same reification core), exactly
            // like `itemize_scalar_store_value`'s plain-scalar `$x = SEQ`
            // store — NOT as a `Scalar` wrapper like `.item()`'s fallback
            // arm below applies. Wrapping in `Value::scalar` drops the
            // NaN-boxed `Kind::Seq` tag, so `is_seq_value()` (a pure tag
            // probe) reports `false` for a value that is still logically a
            // Seq, and the reify-before-stringify guard in
            // `coerce_stringy_operand` never runs: `eq`/interpolation on a
            // still-deferred Seq stored into an Array/Hash element then
            // silently reads the empty not-yet-pulled generation (found via
            // Net::Netmask's `enumerate(:nets)` results compared through the
            // vendored `Test::is`). The `ItemSeq` view is also what keeps a
            // bare `%h<k> .= unique;` statement's implicit sink from consuming
            // the element it just stored (ADR-21448 D1;
            // `t/lang/operators/dot-eq.t`'s `%a<foo>.=unique`).
            //
            // The renderer side of this distinction — a real-array
            // element's `.raku` must still show the BARE form
            // (`[(7, 8).Seq,]`, not `[$((7, 8).Seq),]`) — is
            // `raku_value_as_element`'s own `SeqView::ItemSeq` arm, not this
            // itemization.
            ValueView::Seq(body) => match body.view() {
                SeqView::ItemList | SeqView::ItemSeq => self,
                SeqView::List => Value::seq_body(body.as_item_list_view()),
                SeqView::Seq => Value::seq_body(body.as_item_seq_view()),
            },
            ValueView::Array(..)
            | ValueView::Hash(_)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => self.item(),
            // A raw BOOT scalar box is its high-level value once it is an
            // element (#12881).
            ValueView::Instance { .. } if self.is_boot_scalar_box() => self.hllize_for_binding(),
            ValueView::Instance { .. } => self.with_instance_itemized(true),
            _ => self,
        }
    }

    /// The value a read-only binding cell holds, for a store that COPIES the
    /// value into a fresh element container (a `{...}` / `%(...)` / `[...]`
    /// literal, `.Hash` of Pairs). A routine's read-only parameter handed out
    /// as its result (`sub id($v) { $v }`, `OpCode::ReadonlyParamCell`) is
    /// such a cell: kept as the element, it made the new element refuse
    /// assignment (`{a => id("w")}<a> = 1`, #21444). Any other value,
    /// including a writable cell, is returned unchanged.
    // Cost: O(1).
    pub fn without_readonly_cell(self) -> Value {
        match self.view() {
            ValueView::ContainerRef(cell) if cell.is_readonly() => cell.load(),
            _ => self,
        }
    }

    /// Itemize a value at a real Hash element store.
    ///
    /// Hash elements need a per-entry marker for the Boolean rendering case:
    /// a raw Boolean captured by `*%h` uses Pair shorthand, while a Boolean
    /// assigned into a real Hash element uses the long form.  Other primitive
    /// values already have value-transparent behavior at the existing Hash
    /// read/write chokepoints, so keep them unboxed here.  Aggregate values
    /// retain the existing store-side itemization policy.  Explicit cells and
    /// already-itemized values are unchanged so this operation is idempotent
    /// and never nests a Scalar around an alias.
    pub fn itemize_for_hash_element(self) -> Value {
        match self.view() {
            ValueView::Scalar(_) | ValueView::ContainerRef(_) => self,
            ValueView::Array(..)
            | ValueView::Hash(_)
            | ValueView::Seq(_)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => self.itemize_for_element_store(),
            ValueView::Bool(_) => Value::scalar(self),
            ValueView::Slip(_) => self.with_slip_itemized(true),
            _ => self,
        }
    }

    /// ADR-0040 slice 2: would [`Value::itemize_for_element_store`] actually
    /// change this value? The construction-site hooks (list-assign into
    /// `@a`/`%h`, real-container literal construction) scan a whole element
    /// vector with this *before* touching it, so the overwhelmingly common
    /// cases — a flat array of scalars, and `my @a = @b` where `@b`'s
    /// elements a previous store already itemized — keep sharing the source
    /// `Gc` with no rebuild (ADR-0040 §5.2).
    ///
    /// `Shaped`/`Lazy` arrays are excluded because `ArrayKind::itemize()` is
    /// a no-op on them, so `itemize_for_element_store` would return them
    /// unchanged anyway.
    ///
    /// Answered from the representation tag rather than through `view()`: the
    /// scans run over every element of a freshly built aggregate, and a
    /// `view()` of a lazy `Match` forces it (ADR-0016 P5), which would
    /// materialize every capture a regex produced just to decide that a
    /// `Match` never needs itemizing anyway.
    pub fn needs_element_itemization(&self) -> bool {
        self.0.needs_element_itemization()
    }

    /// The inverse of [`Value::itemize_for_element_store`], for the few
    /// readers that hand out an element's *value* rather than its container.
    /// Measured on raku: `Array.List` decontainerizes (`@c.List[0].VAR.^name`
    /// is `Array`), while `Array.list` keeps the containers
    /// (`@c.list[0].VAR.^name` is `Scalar`) — see ADR-0040 §8.
    pub fn deitemize_element(self) -> Value {
        match self.view() {
            ValueView::Array(items, kind) if kind.is_itemized() => {
                Value::array_with_kind(items.clone(), kind.decontainerize())
            }
            ValueView::Hash(_) if self.hash_is_itemized() => self.with_hash_itemized(false),
            ValueView::Slip(_) if self.slip_is_itemized() => self.with_slip_itemized(false),
            ValueView::Instance { .. } if self.instance_is_itemized() => {
                self.with_instance_itemized(false)
            }
            // A Seq carries its itemization on its handle (the `ItemSeq` /
            // `ItemList` views `itemize_for_element_store` tags): the bare
            // handle reads the same reification core. Without this arm
            // `(a => $seq,).Map<a>` stays `$`-held and `C.new(|$map)` binds
            // `@.a` to one Seq element instead of its values.
            ValueView::Seq(body) => match body.view() {
                crate::value::SeqView::ItemSeq => Value::seq_body(body.as_bare_seq_view()),
                crate::value::SeqView::ItemList => Value::seq_body(body.as_list_view()),
                _ => self,
            },
            ValueView::Scalar(inner) => (*inner).clone(),
            ValueView::ContainerRef(cell) => cell.load().deitemize_element(),
            _ => self,
        }
    }

    /// Binding a container-sigil name — an `@`/`%` signature parameter, or a
    /// `:=` target — hands it the Positional/Associative ITSELF, never an
    /// itemized holder of one. Rakudo's binder decontainerizes, so `sub
    /// f(%h)`, `for %adj.kv -> $k, %v` and `my %b := $(%h)` all see
    /// `{:a(1)}` where the stored element reads back as `${:a(1)}`, and
    /// `for ($(1,2),) -> @v` sees `(1, 2)` rather than `$(1, 2)`.
    ///
    /// Without it the bound name is one item in list context, so `for %v { }`
    /// iterates the whole hash as a single element and `$_.key` dies with
    /// "No such method 'key' for invocant of type 'Hash'"
    /// ([#9006](https://github.com/tokuhirom/mutsu/issues/9006)) — and the
    /// implicit `Associative` constraint on a `:=` target rejects the
    /// itemized holder outright.
    ///
    /// This peels the element holder and the aggregate's own itemization, if
    /// both are present. A literal such as `[ [1, 2], 0 ]` stores its first
    /// element as a Scalar around an `ItemArray`; binding that element to an
    /// `@` parameter must expose the `Array`, not the still-itemized
    /// `ItemArray`. Each step is identity-preserving: the itemization flag is
    /// cleared over the SAME `HashData`/`ArrayData` `Gc`, so `%v<d> = 9`
    /// inside the body still reaches the caller's hash. A `Set`/`Bag`/`Mix`
    /// bound to a `%` name has no itemization to strip and passes through
    /// untouched, keeping its type.
    pub fn deitemize_for_sigil_bind(self) -> Value {
        // Scalar leaves and plain instances carry no item flag (the `_` arm):
        // answer from the tag (ADR-22594).
        if self.is_scalar_leaf() || (self.0.is_instance() && !self.instance_is_itemized()) {
            return self;
        }
        match self.view() {
            ValueView::Scalar(inner) => inner.clone().deitemize_for_sigil_bind(),
            ValueView::ContainerRef(cell) => cell
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .clone()
                .deitemize_for_sigil_bind(),
            ValueView::Array(items, kind) if kind.is_itemized() => {
                Value::array_with_kind(items.clone(), kind.decontainerize())
            }
            // A role mixin over an itemized aggregate (`[1,2,3] but R` held in a
            // `$` variable) binds to `@`/`%` params as the un-itemized aggregate
            // too, keeping the mixin's (shared) state: `for @param` must
            // iterate it (Data::Dump::Tree's `get_columns` blocks).
            ValueView::Mixin(inner, overrides)
                if matches!(
                    inner.view(),
                    ValueView::Array(_, kind) if kind.is_itemized()
                ) || (matches!(inner.view(), ValueView::Hash(_))
                    && inner.hash_is_itemized()) =>
            {
                let bare = inner.as_ref().clone().deitemize_for_sigil_bind();
                Value::Mixin(Arc::new(bare), overrides.clone())
            }
            ValueView::Hash(_) if self.hash_is_itemized() => self.with_hash_itemized(false),
            ValueView::Slip(_) if self.slip_is_itemized() => self.with_slip_itemized(false),
            ValueView::Instance { .. } if self.instance_is_itemized() => {
                self.with_instance_itemized(false)
            }
            _ => self,
        }
    }

    /// ADR-0040 slice 3: the discriminator, stated once. Are this container's
    /// elements `Scalar` containers of their own?
    ///
    /// Raku's model is that a real, mutable `Array`/`Hash` stores each element
    /// in a `Scalar` container, while a `List`/`Seq`/`Range` stores the values
    /// themselves. The *representation* consequence of that (one item in list
    /// context, a `$` in `.raku`) is what slices 1-2 put at the element store;
    /// this is the same fact seen from the *reflection* side, which is the one
    /// place a bare `Int` element still needs the container kind to answer:
    ///
    /// ```text
    /// my @c = 1, (1,2), [3,4];   @c[0..2]>>.VAR>>.^name  is  Scalar Scalar Scalar
    /// my @l := 1, (1,2), [3,4];  @l[0..2]>>.VAR>>.^name  is  Int    List   Array
    /// ```
    ///
    /// `Shaped` and `Lazy` are real `Array` kinds (`my @a[2;2]`, `my @a = ^Inf`)
    /// and so answer `true`, even though `ArrayKind::itemize()` is a no-op on
    /// them. `ItemArray`/`ItemList` are `$[…]`/`$(…)` — the itemization
    /// describes how the aggregate behaves as somebody else's element and says
    /// nothing about its own elements, so they answer the same as the kind they
    /// decontainerize to.
    pub fn elements_are_containers(&self) -> bool {
        match self.view() {
            ValueView::Array(_, kind) => matches!(
                kind,
                ArrayKind::Array
                    | ArrayKind::Shaped
                    | ArrayKind::ItemShaped
                    | ArrayKind::Lazy
                    | ArrayKind::ItemArray
            ),
            // A `Map`, a `Match`'s capture map, a slurpy `*%h` and a
            // `Capture`'s `.hash` all use the `Hash` repr but hold bare values
            // (`HashData::bare_values`) — the hash-side twin of `ArrayKind`'s
            // `List` vs `Array`.
            ValueView::Hash(data) => !data.bare_values,
            ValueView::Scalar(inner) => inner.elements_are_containers(),
            _ => false,
        }
    }

    /// Whether this is an Array, a List or a Hash.
    // Cost: O(1).
    pub fn is_list_or_hash(&self) -> bool {
        matches!(self.view(), ValueView::Array(..) | ValueView::Hash(_))
    }

    /// Whether this and `other` are one Array, List or Hash, whose order beside
    /// itself needs no walk (it may hold itself).
    // Cost: O(1).
    pub fn shares_elements_with(&self, other: &Value) -> bool {
        match (self.view(), other.view()) {
            (ValueView::Array(a, _), ValueView::Array(b, _)) => crate::gc::Gc::ptr_eq(&a, &b),
            (ValueView::Hash(a), ValueView::Hash(b)) => crate::gc::Gc::ptr_eq(&a, &b),
            _ => false,
        }
    }

    /// Read through a `ContainerRef` or explicit `.VAR` container view and apply
    /// `f` to the inner value WITHOUT cloning it.
    pub fn with_deref<R>(&self, f: impl FnOnce(&Value) -> R) -> R {
        if let Some(arc) = self.as_container_ref() {
            // ADR-8069: a published payload-free word is read with one
            // atomic load and no lock (see `value::cell_publish`).
            if let Some(inner) = arc.published_value() {
                return if self.container_ref_is_itemized() {
                    f(&inner.itemize_for_element_store())
                } else {
                    f(&inner)
                };
            }
            // ADR-0068: the cell's own `Mutex` does not exclude the element
            // store, which derives a raw pointer into this same slot and
            // then mutates it with the lock released. Without this a
            // concurrent read clones a half-overwritten `Value` and takes a
            // refcount on a node the writer already dropped. A no-op (one
            // relaxed load) until a VM mutator thread is spawned.
            let _cross_thread =
                crate::value::container_lock::ContainerStructGuard::acquire_for_cell(&arc);
            let inner = arc.lock().unwrap();
            // Collapse a redundant cell chain. A cell whose content is
            // ITSELF a cell is what a `:=` REBIND leaves behind: the new
            // binding's cell is stored *through* the name's old one so the
            // old cell's holders (a caller frame's local slot, which the
            // binding routine cannot reach) follow the rebind. It is never
            // a value anyone means to see, so stopping at the first cell
            // hands the consumer a container where it expects the
            // contained Array/Hash -- `@q.elems` answered 1 and `@q.push`
            // died with "No such method 'push' for invocant of type
            // 'Array'" ([#8759](https://github.com/tokuhirom/mutsu/issues/8759)).
            if inner.is_container_ref() {
                let nested = inner.clone();
                drop(inner);
                return Self::with_deref_chain(nested, f);
            }
            if inner.is_hash_entry_ref_value() {
                // The way to a missing element can lead through this very cell
                // (`@a[0] := @a[0][1]`), so `f` reads it without the lock.
                let token = inner.clone();
                drop(inner);
                return f(&token);
            }
            if self.container_ref_is_itemized() {
                let itemized = inner.clone().itemize_for_element_store();
                f(&itemized)
            } else {
                f(&inner)
            }
        } else if let Some(arc) = self.as_container_view() {
            // Explicit `.VAR` views expose the cell itself and do not carry
            // the holder-local itemization flavour.
            if let Some(inner) = arc.published_value() {
                return f(&inner);
            }
            let _cross_thread =
                crate::value::container_lock::ContainerStructGuard::acquire_for_cell(&arc);
            f(&arc.lock().unwrap())
        } else {
            f(self)
        }
    }

    /// Walk a chain of cells (`ContainerRef` whose content is a `ContainerRef`)
    /// iteratively and apply `f` to the value at its end. A chain is a handful of
    /// cells in practice; one that reaches `MAX_CELL_CHAIN` is a cell reachable
    /// from itself (or a runaway writer), and recursing through it overflowed the
    /// native stack (#15414). The walk stops there and hands `f` the cell it
    /// reached, so the process survives and the caller sees a container.
    // Cost: O(c), c = cells in the chain (bounded by MAX_CELL_CHAIN).
    fn with_deref_chain<R>(start: Value, f: impl FnOnce(&Value) -> R) -> R {
        const MAX_CELL_CHAIN: usize = 4096;
        let mut cur = start;
        for _ in 0..MAX_CELL_CHAIN {
            let next = match cur.view() {
                ValueView::ContainerRef(arc) => {
                    let inner = arc.lock().unwrap_or_else(|e| e.into_inner());
                    if inner.is_container_ref() {
                        inner.clone()
                    } else {
                        drop(inner);
                        return cur.with_deref_single(f);
                    }
                }
                _ => return f(&cur),
            };
            cur = next;
        }
        f(&cur)
    }

    /// [`Value::with_deref`] for a cell whose content is known not to be a cell.
    fn with_deref_single<R>(&self, f: impl FnOnce(&Value) -> R) -> R {
        match self.view() {
            ValueView::ContainerRef(arc) => {
                if let Some(inner) = arc.published_value() {
                    return if self.container_ref_is_itemized() {
                        f(&inner.itemize_for_element_store())
                    } else {
                        f(&inner)
                    };
                }
                let _cross_thread =
                    crate::value::container_lock::ContainerStructGuard::acquire_for_cell(&arc);
                let inner = arc.lock().unwrap_or_else(|e| e.into_inner());
                if inner.is_hash_entry_ref_value() {
                    // As in `with_deref`.
                    let token = inner.clone();
                    drop(inner);
                    return f(&token);
                }
                if self.container_ref_is_itemized() {
                    let itemized = inner.clone().itemize_for_element_store();
                    f(&itemized)
                } else {
                    f(&inner)
                }
            }
            _ => f(self),
        }
    }

    /// Read through a `ContainerRef`, returning an owned clone of the inner value.
    /// Non-ContainerRef values are cloned as-is. Use [`Value::with_deref`] instead
    /// when you only need to read the inner value (it avoids the clone).
    pub fn deref_container(&self) -> Value {
        // A lazy Match is not a container, and viewing it would materialize
        // its attribute map.
        if self.is_lazy_match_value() {
            return self.clone();
        }
        let held = self.with_deref(Value::clone);
        // Read with the cell released: the read takes the lock of the entry's
        // container, and a thread holds one at a time.
        if held.is_hash_entry_ref_value() {
            held.hash_entry_read()
        } else {
            held
        }
    }

    /// Owned counterpart of [`Value::deref_container`]: read through a
    /// `ContainerRef` BY VALUE, cloning ONLY the inner value when `self` is a
    /// ContainerRef; non-ContainerRef values move through with no clone. This is
    /// the canonical move-friendly read chokepoint for hot read opcodes
    /// (`GetLocal`/`GetGlobal`), mirroring how [`Value::into_descalarized`] is the
    /// owned variant of [`Value::descalarize`]. Single-level only (a nested
    /// `ContainerRef` is unwrapped one cell), and it does NOT force an inner
    /// `LazyThunk` nor strip an inner `Scalar` — matching the prior hand-rolled
    /// `arc.load()` reads it replaces. A chain of cells is
    /// collapsed to the value at its end, for the reason [`Value::with_deref`]
    /// gives.
    pub fn into_deref(self) -> Value {
        if self.is_container_ref() {
            self.deref_clone()
        } else {
            self
        }
    }

    /// Whether this is a container, or stands for the one of an element that is
    /// not there: what a store of values reads ([`Value::deref_container`])
    /// before it keeps it.
    // Cost: O(1).
    #[inline]
    pub fn names_container(&self) -> bool {
        self.is_container_ref() || self.is_hash_entry_ref_value()
    }

    /// Whether this stands for an element that is not there, bare or in a cell.
    // Cost: O(1).
    pub fn names_missing_element(&self) -> bool {
        self.is_hash_entry_ref_value()
            || self.is_container_ref() && self.with_deref(Value::is_hash_entry_ref_value)
    }

    /// Replace an element that is not there, bare or in a cell, by what a read
    /// of it answers (the default of its hash or array). Any other value stays.
    // Cost: O(1) for a value that is there; else O(p), p = the entry's path.
    pub fn read_missing_element(&mut self) {
        if self.names_missing_element() {
            *self = self.deref_clone().hash_entry_read();
        }
    }

    /// What an element that copies `self` holds: the value of a container, and
    /// for an element that is not there what a read of it answers.
    // Cost: O(1), but O(p) for a missing element, p = the entry's path.
    pub fn into_copied_element(self) -> Value {
        let held = self.into_deref();
        if held.is_hash_entry_ref_value() {
            held.hash_entry_read()
        } else {
            held
        }
    }

    /// [`Value::into_deref`] of a clone of `self`, without cloning a cell
    /// handle that is only read through: the owned read of a closure's
    /// captured container.
    // Cost: O(c), c = the cells in the chain; O(1) for a plain value or one cell.
    pub fn deref_clone(&self) -> Value {
        if let Some(arc) = self.as_container_ref() {
            // The flavour that counts is the LAST holder's: an attribute's own
            // Scalar cell around an itemized value-share cell (Slice 2e) reads
            // as that itemized share, exactly as `with_deref` recurses into it.
            let mut itemized = self.container_ref_is_itemized();
            // The common read: the cell holds a value, not another cell. It is
            // read through the borrowed `arc`, without the `Gc` clone (and its
            // drop) the walk below needs only to follow a chain.
            let first = if let Some(published) = arc.published_value() {
                // ADR-8069: a payload-free word is never a cell, so this is
                // the end of the chain.
                published
            } else {
                let _cross_thread =
                    crate::value::container_lock::ContainerStructGuard::acquire_for_cell(&arc);
                // A poisoned cell still holds its value: read it, as the
                // stripe lock does after a panic elsewhere.
                let guard = arc.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
                guard.clone()
            };
            if !first.is_container_ref() {
                return if itemized {
                    first.itemize_for_element_store()
                } else {
                    first
                };
            }
            drop(first);
            let mut cell = arc.clone();
            let inner = loop {
                // See `with_deref`: the cell lock alone does not exclude the store.
                let value = {
                    let _cross_thread =
                        crate::value::container_lock::ContainerStructGuard::acquire_for_cell(&cell);
                    let guard = cell.lock().unwrap();
                    guard.clone()
                };
                let nested = match value.view() {
                    ValueView::ContainerRef(next) => Some(next.clone()),
                    _ => None,
                };
                match nested {
                    Some(next) => {
                        itemized = value.container_ref_is_itemized();
                        cell = next;
                    }
                    None => break value,
                }
            };
            return if itemized {
                inner.itemize_for_element_store()
            } else {
                inner
            };
        }
        self.clone()
    }

    /// Store `val` through a `ContainerRef` cell. If the cell currently holds a
    /// `HashEntryRef` deferred token (a boxed `\target` bound to a
    /// not-yet-existent hash key — e.g. the escape analysis boxed a captured
    /// sigilless param before its first write), first materialize the binding:
    /// this cell ITSELF is installed at the token's path (walk-creating any
    /// intermediate hashes), so the hash entry and every holder of the cell
    /// alias the same container from then on. A plain `clone_from` would
    /// overwrite the token and silently drop the hash alias.
    pub fn store_through_cell(arc: &crate::gc::Gc<crate::value::ContainerCell>, val: &Value) {
        let mut inner = arc.lock().unwrap();
        // Tag probes only, never `view()`: a lazy Match on either side (the
        // `$/` cell a substitution publishes each occurrence through) would
        // otherwise be materialized just to see it is neither shape.
        if inner.is_hash_entry_ref_value() {
            // The way to the element can lead through this very cell
            // (`@a[0] := @a[0][1]`), so the walk runs without its lock. It
            // may take the cell out of the element `arc` was borrowed from.
            let (arc, token) = (arc.clone(), inner.clone());
            drop(inner);
            if let Some(terminal) = token.hash_entry_terminal() {
                return Self::store_into_missing_element(&arc, &terminal, val);
            }
            let mut inner = arc.lock().unwrap_or_else(|e| e.into_inner());
            inner.clone_from(val);
            return;
        }
        // A cell whose CONTENTS is itself a `ContainerRef` is a nested-cell
        // shape: a `:=` bind reused a shared cell but the alias's own
        // pre-bind storage slot (its ADR-0024 mainline/closure capture cell)
        // still merely CONTAINS that shared cell rather than BEING it (see
        // `news/2026-08/bind-alias-reverse-write-through-nested-cell.md`).
        // A later PLAIN VALUE write through the alias must write THROUGH to
        // the nested cell, not overwrite the wrapper -- otherwise the write
        // silently severs the alias link the bind established and the
        // source variable never observes it. Peel through any further
        // nesting recursively. A write of a fresh `ContainerRef` (`val`
        // itself is one) is a REBIND of this slot to a different cell -- that
        // legitimately replaces the wrapper's contents, so it falls through
        // to the plain `clone_from` below unchanged. So is a write over an
        // ITEMIZED nested holder: that is an `=` value share of an Array/Hash
        // (Slice 2a/2e, `vm/vm_attr_share.rs`) which the source variable holds
        // too, and a Scalar assignment rebinds the Scalar rather than
        // overwriting the shared source.
        if !val.is_container_ref()
            && inner.is_container_ref()
            && !inner.container_ref_is_itemized()
            && let ValueView::ContainerRef(nested) = inner.view()
            && !crate::gc::Gc::ptr_eq(&nested, arc)
        {
            let nested = nested.clone();
            drop(inner);
            Self::store_through_cell(&nested, val);
            return;
        }
        inner.clone_from(val);
    }

    /// [`Self::store_through_cell`] for the cell `arc` of a variable or an
    /// element bound to the missing element `terminal`.
    // Cost: O(1) amortized.
    fn store_into_missing_element(
        arc: &crate::gc::Gc<crate::value::ContainerCell>,
        terminal: &crate::value::EntryTerminal,
        val: &Value,
    ) {
        let mut inner = arc.lock().unwrap_or_else(|e| e.into_inner());
        if !inner.is_hash_entry_ref_value() {
            // Another thread has made the element meanwhile.
            drop(inner);
            return Self::store_through_cell(arc, val);
        }
        // The element has a container of its own by now: this cell is
        // bound to it, and a value goes there. `val` can be that container
        // (`sub s { $x++ }` makes the element first), but not the word of
        // an Array or a Hash that is assigned.
        let is_container = |v: &Value| v.is_container_ref() && !v.is_element_share_word();
        let made = if is_container(val) {
            Some(val.clone())
        } else {
            terminal.peek().filter(is_container)
        };
        match made.as_ref().map(Value::view) {
            Some(ValueView::ContainerRef(cell)) if !crate::gc::Gc::ptr_eq(&cell, arc) => {
                let cell = cell.clone();
                inner.clone_from(&Value::ContainerRef(cell.clone()));
                drop(inner);
                let is_made = matches!(
                    val.view(),
                    ValueView::ContainerRef(held) if crate::gc::Gc::ptr_eq(&held, &cell)
                );
                if !is_made {
                    Self::store_through_cell(&cell, val);
                }
            }
            _ => {
                // The element's container has its default and its type.
                if let Some(default) = terminal.declared_default()
                    && arc.default_value().is_none()
                {
                    arc.set_default(default);
                }
                if let Some((ty, owner)) = terminal.element_constraint()
                    && crate::value::lookup_container_constraint(arc).is_none()
                {
                    crate::value::register_element_constraint(arc, &ty, &owner);
                }
                terminal.insert(Value::ContainerRef(arc.clone()));
                inner.clone_from(val);
            }
        }
    }

    /// Assign a value into a `ContainerRef`.
    /// Returns `true` if the value was a ContainerRef and the assignment happened.
    pub fn assign_into_container(&self, new_val: Value) -> bool {
        if let ValueView::ContainerRef(arc) = self.view() {
            let mut inner = arc.lock().unwrap();
            *inner = new_val;
            true
        } else {
            false
        }
    }

    /// Create a new shared container holding this value.
    pub fn into_container_ref(self) -> Value {
        Value::ContainerRef(crate::gc::Gc::new(crate::value::ContainerCell::new(self)))
    }

    /// Assign `val` into an array/hash element `slot`. When the slot already
    /// holds a `ContainerRef` cell (a Phase 2 `:=`-bound element), write
    /// *through* the cell so every alias of that element observes the new
    /// value; otherwise replace the slot in place. This is the single element
    /// write chokepoint that keeps a bound element's alias live across writes.
    /// An element that only shares an array or a hash by `=`
    /// ([`Self::is_element_share_word`]) is replaced: the cell is the source's.
    // Cost: O(1).
    pub fn assign_element_slot(slot: &mut Value, val: Value) {
        if slot.is_element_share_word() {
            *slot = val;
        } else if let ValueView::ContainerRef(cell) = slot.view() {
            // A bind to a missing hash key keeps a deferred HashEntryRef in
            // the element cell. Writing through the alias must materialize
            // that token's terminal entry, rather than replacing the token
            // inside the cell and severing the source alias.
            let current = cell.load();
            if matches!(current.view(), ValueView::HashEntryRef { .. }) {
                current.hash_entry_write(val);
            } else {
                *cell.lock().unwrap_or_else(|e| e.into_inner()) = val;
            }
        } else if !val.is_container_ref()
            && matches!(slot.view(), ValueView::HashEntryRef { eager: false, .. })
        {
            // Bound to an element that did not exist (`@b[1] := %h<z>`). A
            // container is not stored there: it takes the place of the token.
            slot.hash_entry_write(val);
        } else {
            *slot = val;
        }
    }

    /// Hash element write chokepoint (Phase 2 Stage 0). The hash analogue of
    /// [`Self::assign_element_slot`]: if the existing entry at `key` is a
    /// `ContainerRef` cell, write *through* it (preserving any `:=` binding);
    /// otherwise insert or replace the entry as a Hash element container.
    ///
    /// Raw values from a `*%h` binding use `hash_bare_values` at construction,
    /// but a later write is a real Hash element store and must create the
    /// per-value container. Routing all writes through this chokepoint also
    /// keeps promoted aliases from being replaced by nested containers.
    // Cost: O(1) expected (one probe; an insert moves `key` in).
    pub fn hash_insert_through(map: &mut ValueMap, key: String, val: Value) {
        match map.get_mut(&key) {
            Some(slot) => drop(Value::hash_store_into_entry(slot, val)),
            None => {
                map.insert(key, val.itemize_for_hash_element());
            }
        }
    }

    /// [`Self::hash_insert_through`] for a borrowed key: an overwrite of a
    /// present entry builds no `String`; only an insert copies the key (#19289).
    // Cost: O(1) expected, plus O(k) to copy a new key, k = key bytes.
    pub fn hash_insert_through_str(map: &mut ValueMap, key: &str, val: Value) {
        drop(Value::hash_replace_through_str(map, key, val));
    }

    /// [`Self::hash_insert_through_str`], handing back the value the store
    /// displaced, so that a caller under a container guard drops it after the
    /// guard. `None` for a new key and for a write through a bound cell.
    // Cost: as `hash_insert_through_str`.
    pub fn hash_replace_through_str(map: &mut ValueMap, key: &str, val: Value) -> Option<Value> {
        match map.get_mut(key) {
            Some(slot) => Value::hash_store_into_entry(slot, val),
            None => map.insert(key.to_owned(), val.itemize_for_hash_element()),
        }
    }

    /// The write into a present hash entry, shared by the two insert forms:
    /// through a `ContainerRef` cell (keeping a `:=` binding), else a
    /// replacement of the entry as a Hash element container.
    // Cost: O(1).
    fn hash_store_into_entry(slot: &mut Value, val: Value) -> Option<Value> {
        if slot.is_container_ref() && !slot.is_element_share_word() {
            Value::assign_element_slot(slot, val);
            None
        } else {
            Some(std::mem::replace(slot, val.itemize_for_hash_element()))
        }
    }

    /// The native `of`-type of the container this value is (`byte` for a
    /// `my byte` variable's cell), `None` for any other value or a cell that is
    /// not native. The multi dispatcher reads it for a container argument
    /// (ADR-15309).
    // Cost: O(1) for a non-native cell (one atomic load); one lock and clone
    // for a native one.
    pub fn native_container_type(&self) -> Option<String> {
        // Tag probe first: `view()` on a lazy Match would materialize it.
        if !self.is_container_ref() {
            return None;
        }
        match self.view() {
            ValueView::ContainerRef(cell) => cell.native_type_name(),
            _ => None,
        }
    }

    /// Tag probe (never decodes `view()`): this runs on every `GetLocal`, and
    /// a `view()` on a lazy Match would materialize it just to see it is not
    /// a `ContainerRef`.
    #[inline]
    pub fn is_container_ref(&self) -> bool {
        self.0.is_container_ref()
    }

    /// Whether an element store may overwrite this word in place, decided
    /// from its kind tag without building a view: the element's own container
    /// (a cell, a `Scalar`, a `Proxy`, a variable reference) takes the store
    /// itself, and a `Pair` may be a binding marker its view has to settle.
    // Cost: O(1).
    #[inline(always)]
    pub fn element_store_shape(&self) -> nanbox::ElementStoreShape {
        self.0.element_store_shape()
    }

    /// Whether this `ContainerRef` holder carries the itemized flavour.
    pub fn container_ref_is_itemized(&self) -> bool {
        self.0.is_container_ref_itemized() || self.0.is_container_ref_bound_itemized()
    }

    /// Whether this element word is a `=` value share of a container
    /// (`@aoa[i] = @row`, `@a.push(@b)`): the element holds the source's cell
    /// through the itemized `ContainerRef` flavour, while the source variable
    /// (and any `:=` alias) holds the plain one. A non-bind reassignment of
    /// such an element replaces the word instead of writing through the cell,
    /// so the source stays unaffected. The word itself is the mark (ADR-0097),
    /// so a later `:=` bind of the element -- which stores a plain word --
    /// clears it, and it travels with the element through splice or copy.
    // Cost: O(1), a tag probe.
    pub fn is_element_share_word(&self) -> bool {
        self.0.is_container_ref_itemized()
    }

    /// Autovivify a hash entry: if the key doesn't exist, insert an empty Hash.
    /// Returns a `HashEntryRef` pointing to the entry in the parent hash.
    /// Uses interior mutation of the `Arc<HashMap>` so that **all** clones of
    /// the same `Arc` observe the change.  This relies on no `&HashMap` borrow
    /// being live across the call (the aliased-mutation contract in
    /// `aliased_mut.rs`); cross-thread sharing of the same `Arc` is the tracked,
    /// pre-existing gap documented there.
    ///
    /// Look up a key in a Hash value by string key.
    pub fn hash_get_str(&self, key: &str) -> Option<Value> {
        match self.view() {
            ValueView::Hash(arc) => arc.get(key).cloned(),
            ValueView::Mixin(inner, _) => inner.hash_get_str(key),
            ValueView::Scalar(inner) => inner.hash_get_str(key),
            _ => None,
        }
    }

    /// Returns `None` if `self` is not a `Value::Hash`.
    pub fn hash_autovivify(&self, key: &str) -> Option<Value> {
        if let ValueView::Hash(arc) = self.view() {
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the map is live across the write.
            let data = unsafe { crate::value::gc_contents_mut(&arc) };
            if !data.map.contains_key(key) {
                let new_hash = Value::hash(ValueMap::default());
                data.map.insert(key.to_string(), new_hash);
            }
            // The entry exists (created just above if missing): an EAGER token,
            // whose reads see through to the plain entry value (`is raw`
            // reduce lvalue descent).
            Some(Value::from_repr(ValueRepr::HashEntryRef {
                root: crate::value::EntryRoot::Hash(arc.clone()),
                path: vec![crate::value::EntryStep::Key(key.to_string())],
                eager: true,
            }))
        } else {
            None
        }
    }

    /// Autovivifying hash element access for bind descent — the hash analogue of
    /// [`array_slot_ref`](crate::value::Value::array_slot_ref) (Phase 2). Instead of the stale `HashEntryRef`
    /// back-reference, it returns a first-class value that survives COW:
    /// - an existing `ContainerRef` cell is returned as-is (already aliased);
    /// - an existing container leaf (Array/Hash) is returned by value — it shares
    ///   the inner Arc, so descent and the eventual leaf write land in the same
    ///   physical container (no back-reference needed, like the lazy op);
    /// - an existing scalar leaf is promoted in place to a shared `ContainerRef`
    ///   cell and that cell is returned (the bind aliases it by cell identity);
    /// - a missing key is autovivified to an empty Hash (the old descent
    ///   behavior) and returned by value (shared Arc).
    pub fn hash_autovivify_cell(&self, key: &str) -> Option<Value> {
        if let ValueView::Hash(arc) = self.view() {
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the map is live across the write.
            let data = unsafe { crate::value::gc_contents_mut(&arc) };
            // A typed hash's value constraint rides on the promoted cell (see
            // `array_slot_ref`).
            let value_type = data.value_type.clone();
            // See `array_slot_ref` for why the owner name comes from the
            // container descriptor, with the bare sigil as the fallback.
            let owner = data
                .descriptor_name
                .as_deref()
                .filter(|n| n.starts_with('%'))
                .unwrap_or("%")
                .to_string();
            match data.map.get_mut(key) {
                Some(elem) => {
                    if let ValueView::ContainerRef(cell) = elem.view() {
                        return Some(Value::ContainerRef(cell.clone()));
                    }
                    if matches!(elem.view(), ValueView::Array(..) | ValueView::Hash(..)) {
                        return Some(elem.clone());
                    }
                    // Built from a copy and published with one store, as in
                    // `array_slot_ref` (#17781).
                    let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(elem.clone()));
                    // See `array_slot_ref` for why the owner name starts as
                    // the bare sigil.
                    if let Some(tc) = value_type.as_deref() {
                        crate::value::register_element_constraint(&cell, tc, &owner);
                    }
                    *elem = Value::ContainerRef(cell.clone());
                    Some(Value::ContainerRef(cell))
                }
                None => {
                    let new_hash = Value::hash(ValueMap::default());
                    data.map.insert(key.to_string(), new_hash.clone());
                    Some(new_hash)
                }
            }
        } else {
            None
        }
    }

    /// Record `key` as the key object behind the object-hash store key `which`
    /// (`HashData::original_keys`), in place. A no-op on a non-hash.
    // Cost: O(1) expected.
    pub fn hash_record_original_key(&self, which: &str, key: &Value) {
        if let ValueView::Hash(arc) = self.view() {
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the map is live across the write.
            let data = unsafe { crate::value::gc_contents_mut(&arc) };
            data.original_keys
                .get_or_insert_with(ValueMap::default)
                .insert(which.to_string(), key.clone());
        }
    }

    /// Autovivify a hash entry with a scalar value (for binding/assignment).
    /// Inserts the given value at the key if missing, or replaces the existing value.
    /// Returns the value stored at the key after the operation.
    /// Uses the same interior-mutation approach as `hash_autovivify`.
    pub fn hash_assign_at(&self, key: &str, val: Value) -> Option<Value> {
        if let ValueView::Hash(arc) = self.view() {
            // SAFETY: aliased in-place mutation of a shared container; see
            // `gc_contents_mut`. No borrow into the map is live across the write.
            let data = unsafe { crate::value::gc_contents_mut(&arc) };
            Value::hash_insert_through(&mut data.map, key.to_string(), val.clone());
            Some(val)
        } else {
            None
        }
    }

    /// Read the current value a `HashEntryRef` points to, walking its `path`
    /// READ-ONLY (no autovivification). Returns `Any` if any intermediate level
    /// is missing or not a hash, or if the terminal key is absent — so a bind to
    /// a not-yet-existent entry reads as `Any` without polluting `:exists`.
    ///
    /// A deferred missing-key bind connects ONLY when written THROUGH the
    /// bound var (`store_through_cell` installs a `ContainerRef` cell at the
    /// path on first write). A terminal holding a plain value was written
    /// independently through the hash path AFTER the bind — rakudo does not
    /// retro-bind that (t/phantom-entry-bind.t), so it reads as `Any` here.
    /// (Pre-§3, the independent write COW-detached the root and the token's
    /// captured `Gc` stayed empty, which masked this; in-place hash writes
    /// now reach the captured root, so the connect condition must be the
    /// cell identity, not mere path existence.)
    /// An EAGER token (`hash_autovivify`, `is raw` reduce descent) reads
    /// through to the plain entry value — its entry was created with the
    /// token, so path existence IS the connection.
    pub fn hash_entry_read(&self) -> Value {
        let eager = match self.view() {
            ValueView::HashEntryRef { eager, .. } => eager,
            _ => return self.clone(),
        };
        // A path whose intermediate levels are missing (or are not the
        // container kind their step addresses) has no terminal yet — the
        // deferred bind reads as its declared type, else as `Any`, without
        // creating anything.
        let Some(terminal) = self.hash_entry_locate() else {
            return self
                .hash_entry_missing_type()
                .unwrap_or_else(|| Value::Package(crate::symbol::wk::any()));
        };
        // An unconnected slot reads as what an unwritten slot of that container
        // holds: `Any` for a hash entry, the element hole (`Int`, an
        // `is default(...)` value) for an array index past the end.
        let Some(entry) = terminal.peek() else {
            return terminal.unwritten_read();
        };
        match entry.view() {
            ValueView::ContainerRef(cell) => cell.load(),
            _ if eager => entry.clone(),
            _ => terminal.unwritten_read(),
        }
    }
}
