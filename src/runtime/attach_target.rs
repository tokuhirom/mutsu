//! The compile-time resolver `$*R` a module's `sub EXPORT` sees, and the
//! phasers it attaches to the importing scope.
//!
//! Under Rakudo's RakuAST frontend a module that wants to run code when the
//! scope that `use`d it is left (FINALIZER's "finalize my resources" idiom)
//! asks the resolver for that scope and hands it a phaser:
//!
//! ```raku
//! ($*R.find-attach-target('block') // $*R.find-attach-target('compunit'))
//!   .add-leave-phaser: LeavePhaser.new(&FINALIZE)
//! ```
//!
//! mutsu's compile-time surface is the RakuAST-shaped one (ADR-0098 §2.1 —
//! there is no `$*W` World), so this is the branch it honours. mutsu runs a
//! module's `EXPORT` when the `use` statement *executes* rather than when it is
//! compiled, but it executes it at exactly the right place: inside the
//! importing block's [`crate::opcode::OpCode::ImportScope`] region, once per
//! entry into that block. So "attach a LEAVE phaser to the block" becomes
//! "queue this callable on the block's open import scope", and the region runs
//! the queue, last attached first, however the block is left. That is the same
//! observable behaviour as a LEAVE compiled into the block, with one ordering
//! caveat: an attached phaser runs after the LEAVE phasers written in the
//! block itself, as though it had been declared before all of them.
//!
//! The attach targets mirror what rakudo reports (measured on 2026.07 with
//! `RAKUDO_RAKUAST=1`): `'block'` is the innermost enclosing block or routine
//! body and is `Nil` at a compunit's top level, `'compunit'` is always the
//! compunit that holds the `use`, and any other name is `Nil`.
//!
//! The BEGIN-time preload (`OpCode::PreloadModule`) also runs `EXPORT`, but at
//! the head of the unit rather than at the `use`; the in-position `use` runs it
//! again where it belongs. A phaser attached during the preload is therefore
//! dropped, or the block would get it twice.

use crate::value::ItemValueExt;
use super::*;
use crate::value::ValueView;

/// `$*R.^name` under rakudo's RakuAST frontend.
pub(crate) const RESOLVER_CLASS: &str = "RakuAST::Resolver::Compile";
/// An attach target handle. It stands for the block / compunit node rakudo
/// would hand back, and only has to accept `add-leave-phaser`.
pub(crate) const ATTACH_TARGET_CLASS: &str = "Mutsu::AttachTarget";

/// The attribute that marks a `Block` handle as the owner of a variable
/// declaration (`Variable.block`).
/// The phaser kinds `Variable.block.add_phaser` accepts: the ones a block's
/// own queue runs around its body.
pub(crate) const VAR_TRAIT_PHASER_KINDS: &[&str] = &[
    "ENTER", "LEAVE", "KEEP", "UNDO", "FIRST", "NEXT", "LAST", "PRE", "POST",
];

pub(crate) const VARIABLE_BLOCK_MARK: &str = "__mutsu_var_block";

/// The resolver attribute holding the block scope `$*R.current-scope`
/// answers for a `use` inside a block.
const BLOCK_SCOPE_ATTR: &str = "current-block-scope";

/// The LEAVE phasers attached to one module body's own compunit while it
/// loads, plus the import-scope depth its body started at: a `use` whose
/// depth is no deeper than that is at the module's top level, with no
/// enclosing block of its own. A CHECK rewrite supersedes the phasers the
/// original compunit installed and leaves only those of the replacement tree.
pub(crate) struct CompunitLeaveFrame {
    pub(crate) import_base: usize,
    pub(crate) phasers: Vec<Value>,
    pub(crate) end_indices: Vec<u32>,
    pub(crate) superseded: bool,
}

/// Where an attach target handle files a phaser.
enum Target {
    /// The import scope at this 1-based depth of `import_scope_stack`.
    Block(usize),
    /// The compunit frame at this depth: 0 is the main program, `n` is
    /// `compunit_leave_frames[n - 1]`.
    Compunit(usize),
    /// Attached during the BEGIN-time preload; the in-position `use` attaches
    /// again.
    Discard,
}

fn int_attr(target: &Value, name: &str) -> Option<i64> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    match attributes.as_map().get(name)?.view() {
        ValueView::Int(n) => Some(n),
        _ => None,
    }
}

fn target_handle(kind: &str, depth: usize) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("kind".to_string(), Value::str(kind.to_string()));
    attrs.insert("depth".to_string(), Value::int(depth as i64));
    Value::make_instance(crate::symbol::Symbol::intern(ATTACH_TARGET_CLASS), attrs)
}

/// A fresh block-scope node: what `$*R.current-scope` answers for a block
/// other than the unit's (its identity keys CompUnit::Util's installs).
// Cost: O(1).
pub(crate) fn begin_block_scope_node() -> Value {
    Value::rakuast(Box::new(crate::rakuast::RakuAstNode {
        class: crate::rakuast::RakuAstClass::Block,
        fields: Vec::new(),
        origin: Default::default(),
    }))
}

/// `$*R`'s `$!export-package`: the `EXPORT` package of the unit being compiled.
// Cost: O(1).
fn unit_export_package() -> Value {
    Value::package(crate::symbol::Symbol::intern(
        crate::runtime::begin_scope_host::UNIT_EXPORT_PACKAGE,
    ))
}

/// The attribute of a resolver holding the scope nodes `push-scope` pushed,
/// outermost first.
const RESOLVER_SCOPES_ATTR: &str = "scopes";

/// The scope nodes `resolver` has pushed (`push-scope`), outermost first;
/// empty for anything that is not a resolver.
// Cost: O(s), s = pushed scopes.
pub(crate) fn resolver_scopes(resolver: &Value) -> Vec<Value> {
    let ValueView::Instance { attributes, .. } = resolver.view() else {
        return Vec::new();
    };
    match attributes.as_map().get(RESOLVER_SCOPES_ATTR).map(Value::view) {
        Some(ValueView::Array(items, _)) => items.as_slice().to_vec(),
        _ => Vec::new(),
    }
}

// Cost: O(1).
fn set_resolver_scopes(resolver: &Value, scopes: Vec<Value>) {
    if let ValueView::Instance { attributes, .. } = resolver.view() {
        attributes.insert(RESOLVER_SCOPES_ATTR, Value::vm_array(scopes));
    }
}

/// The resolver object `$*CU.resolver` and `$!resolver` answer: the same
/// opaque handle `$*R` is, standing for the unit's own scope.
// Cost: O(1).
pub(crate) fn compile_resolver_handle() -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("depth".to_string(), Value::int(-1));
    attrs.insert("compunit".to_string(), Value::int(0));
    attrs.insert("export-package".to_string(), unit_export_package());
    Value::make_instance(crate::symbol::Symbol::intern(RESOLVER_CLASS), attrs)
}

impl Interpreter {
    /// Bind `$*R` for the duration of a `sub EXPORT` call, recording the
    /// in-position `use` it answers for (see the module docs). Always a fresh
    /// binding: every `use` has its own attach targets.
    pub(super) fn bind_compile_time_resolver(&mut self) {
        let depth = self.module.use_attach_depth.map_or(-1, |d| d as i64);
        let mut attrs = HashMap::new();
        attrs.insert("depth".to_string(), Value::int(depth));
        attrs.insert(
            "compunit".to_string(),
            Value::int(self.control.compunit_leave_frames.len() as i64),
        );
        attrs.insert("export-package".to_string(), unit_export_package());
        self.env.insert(
            "*R".to_string(),
            Value::make_instance(crate::symbol::Symbol::intern(RESOLVER_CLASS), attrs),
        );
    }

    /// Run `body` as the in-position `use` at the current import-scope depth,
    /// so a `$*R` bound by its EXPORT resolves against this block.
    pub(crate) fn with_use_attach_depth<T>(&mut self, body: impl FnOnce(&mut Self) -> T) -> T {
        let saved = self
            .module
            .use_attach_depth
            .replace(self.module.import_scope_stack.len());
        let result = body(self);
        self.module.use_attach_depth = saved;
        result
    }

    /// Run `body` with no in-position `use` recorded: a BEGIN-time preload.
    pub(crate) fn without_use_attach_depth<T>(&mut self, body: impl FnOnce(&mut Self) -> T) -> T {
        let saved = self.module.use_attach_depth.take();
        let result = body(self);
        self.module.use_attach_depth = saved;
        result
    }

    /// Run a module body — or an `EVAL`'d string, which is a compunit too — as
    /// its own compunit, then its attached LEAVE phasers. A body that died
    /// keeps its own error; a phaser error only surfaces when the body
    /// succeeded.
    pub(crate) fn run_compunit<T>(
        &mut self,
        body: impl FnOnce(&mut Self) -> Result<T, RuntimeError>,
    ) -> Result<T, RuntimeError> {
        self.control.compunit_leave_frames.push(CompunitLeaveFrame {
            import_base: self.module.import_scope_stack.len(),
            phasers: Vec::new(),
            end_indices: Vec::new(),
            superseded: false,
        });
        let result = body(self);
        let frame = self
            .control
            .compunit_leave_frames
            .pop()
            .expect("compunit leave frame pushed above");
        let leave = if frame.superseded {
            Ok(())
        } else {
            self.run_attached_leave_phasers(frame.phasers)
        };
        let value = result?;
        leave.map(|()| value)
    }

    /// The main program's attached LEAVE phasers, run once its mainline is done.
    pub(crate) fn run_mainline_leave_phasers(&mut self) -> Result<(), RuntimeError> {
        let phasers = std::mem::take(&mut self.control.mainline_leave_phasers);
        self.run_attached_leave_phasers(phasers)
    }


    /// Run attached LEAVE phasers last-attached first. Every phaser runs even
    /// when an earlier one dies; the first error is the one reported.
    // Cost: O(p) calls, p = attached phasers.
    pub(crate) fn run_attached_leave_phasers(
        &mut self,
        phasers: Vec<Value>,
    ) -> Result<(), RuntimeError> {
        let mut first_err = None;
        for code in phasers.into_iter().rev() {
            if let Err(e) = self.call_sub_value(code, Vec::new())
                && first_err.is_none()
            {
                first_err = Some(e);
            }
        }
        first_err.map_or(Ok(()), Err)
    }

    /// Native methods of `$*R` and its attach targets. `None` for a method
    /// neither has, so ordinary dispatch reports it.
    pub(crate) fn dispatch_attach_target_method(
        &mut self,
        class_name: &str,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        match (class_name, method) {
            // Cost: O(1).
            (RESOLVER_CLASS, "find-attach-target") => {
                let name = args.first().map(Value::to_string_value).unwrap_or_default();
                Some(Ok(self.control.find_attach_target(target, &name)))
            }
            // Cost: O(1) plus the phaser's `meta-object` call.
            (ATTACH_TARGET_CLASS, "add-leave-phaser") => {
                let Some(phaser) = args.first().cloned() else {
                    return Some(Err(RuntimeError::new(
                        "add-leave-phaser needs the phaser to attach",
                    )));
                };
                Some(self.add_leave_phaser(target, phaser))
            }
            // Inside a block, the scope a `use` is compiled in is that block,
            // not the unit (`set-lexpad` installs there, `set-unit` into `$*CU`,
            // #15371). The node is kept on the resolver, so every call of the
            // hook answers the same one (CompUnit::Util keys its installs by
            // the scope's identity).
            // Cost: O(1).
            // The BEGIN-time preload's run of a hook (`depth` -1, see the
            // module docs) stands for a `use` inside a block too: only nested
            // `use`s are preloaded. A module body's own BEGIN is no hook.
            (RESOLVER_CLASS, "current-scope")
                if match int_attr(target, "depth") {
                    Some(d) if d >= 0 => !self.control.find_attach_target(target, "block").is_nil(),
                    _ => !self.module.export_hook_importer_envs.is_empty(),
                } =>
            {
                let ValueView::Instance { attributes, .. } = target.view() else {
                    return None;
                };
                if let Some(scope) = attributes.as_map().get(BLOCK_SCOPE_ATTR).cloned() {
                    return Some(Ok(scope));
                }
                let scope = begin_block_scope_node();
                attributes.insert(BLOCK_SCOPE_ATTR, scope.clone());
                Some(Ok(scope))
            }
            // The scope stack a CHECK-time pass pushes the unit's scope nodes
            // onto (#17501). Each push or pop answers a fresh list, so a
            // `.clone` of the resolver keeps its own stack.
            // Cost: O(s), s = pushed scopes.
            (RESOLVER_CLASS, "push-scope") => {
                let scope = args.first().cloned().unwrap_or(Value::NIL);
                let mut scopes = resolver_scopes(target);
                scopes.push(scope);
                set_resolver_scopes(target, scopes);
                Some(Ok(Value::NIL))
            }
            // Cost: O(s), s = pushed scopes.
            (RESOLVER_CLASS, "pop-scope") => {
                let mut scopes = resolver_scopes(target);
                let popped = scopes.pop().unwrap_or(Value::NIL);
                set_resolver_scopes(target, scopes);
                Some(Ok(popped))
            }
            // Cost: O(s * k), s = pushed scopes, k = size of a scope's own statements.
            (RESOLVER_CLASS, "resolve-lexical") if !resolver_scopes(target).is_empty() => {
                let name = args.first().map(Value::to_string_value).unwrap_or_default();
                let scopes = resolver_scopes(target);
                let imported = |routine: &str| self.unit_routine_imported(routine);
                let imported_type =
                    |name: &str| self.types.has_class(name) || self.slang_minted_type(name);
                Some(Ok((crate::rakuast::resolve_lexical(
                    &crate::rakuast::Item::from_values(&scopes),
                    &name,
                    &imported,
                    &imported_type,
                )
                .unwrap_or(crate::rakuast::Item::from(Value::NIL))).to_value()))
            }
            (RESOLVER_CLASS, _) => self.dispatch_begin_scope_method(method, args),
            _ => None,
        }
    }


    fn add_leave_phaser(&mut self, target: &Value, phaser: Value) -> Result<Value, RuntimeError> {
        let kind = match target.view() {
            ValueView::Instance { attributes, .. } => attributes
                .as_map()
                .get(crate::sym!("kind"))
                .map(Value::to_string_value)
                .unwrap_or_default(),
            _ => String::new(),
        };
        let depth = int_attr(target, "depth").unwrap_or(0).max(0) as usize;
        let place = match kind.as_str() {
            "block" => Target::Block(depth),
            "compunit" => Target::Compunit(depth),
            _ => Target::Discard,
        };
        if matches!(place, Target::Discard) {
            // A parse-time load's hook map cannot stand in for this run: the
            // in-position `use` has to run the hook again to attach it.
            crate::runtime::compile_time_use::note_hook_reached_importer();
            return Ok(Value::NIL);
        }
        // The phaser node's `meta-object` is the code it runs — for a phaser
        // written in source that is its compiled block; a subclass that wraps
        // an already-compiled callable (FINALIZER's `LeavePhaser`) returns that.
        // Read through the attribute container a `method meta-object { &!code }`
        // hands back: the queue stores the callable itself.
        let code = self
            .call_method_with_values(phaser, "meta-object", Vec::new())?
            .deref_container();
        match place {
            Target::Block(depth) => match depth
                .checked_sub(1)
                .and_then(|i| self.module.import_scope_stack.get_mut(i))
            {
                Some(scope) => scope.leave_phasers.push(code),
                None => {
                    return Err(RuntimeError::new(
                        "add-leave-phaser: the block this target names has already been left",
                    ));
                }
            },
            Target::Compunit(0) => self.control.mainline_leave_phasers.push(code),
            Target::Compunit(n) => match self.control.compunit_leave_frames.get_mut(n - 1) {
                Some(frame) => frame.phasers.push(code),
                None => {
                    return Err(RuntimeError::new(
                        "add-leave-phaser: the compunit this target names has finished loading",
                    ));
                }
            },
            Target::Discard => {}
        }
        Ok(Value::NIL)
    }

    /// Every attached-but-not-yet-run LEAVE phaser, for the GC root walk.
    pub(crate) fn attached_leave_phasers(&self) -> impl Iterator<Item = &Value> {
        self.module
            .import_scope_stack
            .iter()
            .flat_map(|scope| scope.leave_phasers.iter())
            .chain(
                self.control
                    .compunit_leave_frames
                    .iter()
                    .flat_map(|frame| frame.phasers.iter()),
            )
            .chain(self.control.mainline_leave_phasers.iter())
            .chain(self.control.var_trait_phasers.values().flatten().map(|(_, code)| code))
    }

    /// The `Block` handle `Variable.block` answers (`.^name` is `Block`).
    /// `Variable.var` on the `Variable` a variable trait handler receives:
    /// the variable's container, holding what it holds now. A value the
    /// handler already assigned through `.var` is what the variable holds
    /// from then on, though the declaring frame only sees it once the handler
    /// returns. `None` for a receiver that describes no variable.
    // Cost: O(1) plus one environment lookup of the variable's name.
    pub(crate) fn variable_var(&mut self, target: &Value) -> Option<Value> {
        let source_name = Self::var_target_from_meta_value(target)?;
        // The cell the trait op put on the `Variable` object (#21984) comes
        // before a by-name read: a handler declared outside a package body
        // reads the package's `our` scalar by name as a different store.
        let own_cell = || match target.view() {
            ValueView::Instance { attributes, .. } => attributes
                .as_map()
                .get(crate::sym!("__mutsu_var_value"))
                .filter(|v| v.is_container_ref())
                .cloned(),
            _ => None,
        };
        let source_value = self
            .types
            .trait_capture
            .value
            .clone()
            .filter(|v| !Self::is_mixed_variable_object(v))
            .filter(|_| self.types.trait_capture.key.as_deref() == Some(source_name.as_str()))
            .or_else(own_cell)
            .or_else(|| self.get_env_with_main_alias(&source_name))
            .or_else(|| match target.view() {
                ValueView::Instance { attributes, .. } => {
                    attributes.as_map().get(crate::sym!("__mutsu_var_value")).cloned()
                }
                _ => None,
            })
            .unwrap_or(Value::NIL);
        // A celled scalar declaration (ADR-20492 §5.3): `.var` is its Scalar
        // container itself, so `nqp::getattr` / `bindattr` of its
        // `'$!descriptor'` reach the cell every later store goes through.
        if !source_name.starts_with(['@', '%', '&']) && source_value.is_container_ref() {
            return Some(source_value);
        }
        // A variable a parse-time trait reaches lives in a shared cell (the
        // unit pad's container, a nested scope's copy, #20166): the VarRef
        // holds what the cell holds, as for a variable held in place.
        let source_value = source_value.deref_container();
        Some(Value::varref(
            crate::symbol::Symbol::intern(&source_name),
            source_value,
            None,
        ))
    }


    /// `Variable.willdo(&code)`: a block that calls `code` with what the
    /// `variable` holds when the block runs. It is a composition of `code` with
    /// the `Variable` itself (`willdo_operand`).
    // Cost: O(1).
    pub(crate) fn variable_willdo(variable: &Value, code: Value) -> Value {
        let mut env = crate::env::Env::new();
        env.insert("__mutsu_compose_left".to_string(), code);
        env.insert("__mutsu_compose_right".to_string(), variable.clone());
        env.insert("__mutsu_callable_type".to_string(), Value::str("Block".to_string()));
        let none = crate::sym!("");
        Value::make_sub(none, none, Vec::new(), Vec::new(), Vec::new(), false, env)
    }

    /// What the variable of a `Variable.willdo` block holds now, for the right
    /// operand of a composition; `None` for one that is a routine.
    // Cost: O(1), or the cost of `variable_var`.
    pub(crate) fn willdo_operand(&mut self, right: &Value) -> Option<Value> {
        let ValueView::Instance { class_name, .. } = right.view() else {
            return None;
        };
        if class_name != crate::sym!("Variable") {
            return None;
        }
        self.variable_var(right)
    }

    /// `Variable.block.add_phaser(NAME, code)` from a variable trait handler.
    ///
    /// Rakudo applies a variable's traits at compile time, so a phaser added
    /// here belongs to the block's phaser queue. A trait of a nested scope is
    /// lifted into the BEGIN prologue (ADR-0134), which is that compile time:
    /// its phaser is filed under the declaration's site, and the scope's own
    /// `ENTER`/`LEAVE`/`KEEP`/`UNDO` phasers, emitted ahead of its body,
    /// replay it (`replay_var_trait_phasers`). A trait that runs at the
    /// declaration itself (unit level, package bodies) has already missed the
    /// block's queue, so an `ENTER` phaser runs at once. See ADR-12131.
    // Cost: O(1) plus the phaser's own run.
    pub(crate) fn dispatch_variable_block_method(
        &mut self,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method != "add_phaser" {
            return None;
        }
        let kind = args.first().map(Value::to_string_value).unwrap_or_default();
        let Some(code) = args.get(1).cloned() else {
            return Some(Err(RuntimeError::new(
                "add_phaser needs the phaser name and the code to run",
            )));
        };
        if !VAR_TRAIT_PHASER_KINDS.contains(&kind.as_str()) {
            return Some(Err(RuntimeError::new(format!(
                "add_phaser: only {} phasers can be added from a variable trait, not {kind}",
                VAR_TRAIT_PHASER_KINDS.join("/")
            ))));
        }
        if let Some(site) = self.control.var_trait_site.clone() {
            self.control
                .var_trait_phasers
                .entry(site.site)
                .or_default()
                .push((kind, code));
            return Some(Ok(Value::NIL));
        }
        if kind != "ENTER" {
            return Some(Err(RuntimeError::new(format!(
                "add_phaser: a {kind} phaser can only be added from a variable trait of a nested block"
            ))));
        }
        Some(self.call_sub_value(code, Vec::new()).map(|_| Value::NIL))
    }

    /// Run the `kind` phasers the lifted variable traits of declaration `site`
    /// added, in the order they were added (reverse for the exit kinds). The
    /// `Variable` they hold reads and writes `name` in the block's frame; the
    /// value a phaser assigns through `Variable.var` is returned for the
    /// caller to store. A `Variable.willdo` block gets `held`, the variable
    /// as the block's frame has it.
    // Cost: O(p) phaser calls, p = phasers added at `site`.
    pub(crate) fn replay_var_trait_phasers(
        &mut self,
        site: &str,
        kind: &str,
        name: &str,
        held: Option<Value>,
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(all) = self.control.var_trait_phasers.get(site) else {
            return Ok(None);
        };
        let mut phasers: Vec<Value> = all
            .iter()
            .filter(|(k, _)| k == kind)
            .map(|(_, code)| code.clone())
            .collect();
        if !matches!(kind, "ENTER" | "FIRST" | "NEXT" | "LAST" | "PRE") {
            phasers.reverse();
        }
        if phasers.is_empty() {
            return Ok(None);
        }
        let saved_key = self.types.trait_capture.key.replace(name.to_string());
        let saved_value = self.types.trait_capture.value.take();
        let mut result = Ok(());
        // A scalar goes in as a container, which the block may assign to.
        let scalar = !name.starts_with(['@', '%', '&']);
        let in_cell = held.as_ref().is_some_and(Value::is_container_ref);
        let held = match held {
            Some(held) if !held.is_nil() => held,
            _ if scalar => Value::package(crate::sym!("Any")),
            _ if name.starts_with('@') => Value::real_array(Vec::new()),
            _ if name.starts_with('%') => Value::hash(crate::value::HashData::default()),
            _ => Value::NIL,
        };
        let held = if scalar && !in_cell {
            held.into_container_ref()
        } else {
            held
        };
        for code in phasers {
            let answer = match willdo_code(&code) {
                Some(code) => self.call_sub_value(code, vec![held.clone()]).inspect(|_| {
                    if scalar && !in_cell {
                        self.types.trait_capture.value = Some(held.deref_container());
                    }
                }),
                None => self.call_sub_value(code, Vec::new()),
            };
            if let Err(e) = answer {
                result = Err(e);
                break;
            }
        }
        self.types.trait_capture.key = saved_key;
        let written = std::mem::replace(&mut self.types.trait_capture.value, saved_value);
        result.map(|()| written)
    }
}

/// The code a [`Interpreter::variable_willdo`] block calls; `None` for any
/// other code object.
// Cost: O(1).
fn willdo_code(block: &Value) -> Option<Value> {
    let ValueView::Sub(data) = block.view() else {
        return None;
    };
    let right = data.env.get_sym(crate::sym!("__mutsu_compose_right"))?;
    if !matches!(right.view(), ValueView::Instance { class_name, .. } if class_name == crate::sym!("Variable"))
    {
        return None;
    }
    data.env.get_sym(crate::sym!("__mutsu_compose_left")).cloned()
}

impl crate::runtime::control_state::ControlState {
    fn find_attach_target(&self, resolver: &Value, name: &str) -> Value {
        let depth = int_attr(resolver, "depth").unwrap_or(-1);
        let compunit = int_attr(resolver, "compunit").unwrap_or(0).max(0) as usize;
        if depth < 0 {
            // The preload's EXPORT run: see the module docs.
            return match name {
                "block" | "compunit" => target_handle("discard", 0),
                _ => Value::NIL,
            };
        }
        let depth = depth as usize;
        match name {
            "block" => {
                let base = compunit
                    .checked_sub(1)
                    .and_then(|i| self.compunit_leave_frames.get(i))
                    .map_or(0, |frame| frame.import_base);
                if depth > base {
                    target_handle("block", depth)
                } else {
                    Value::NIL
                }
            }
            "compunit" => target_handle("compunit", compunit),
            _ => Value::NIL,
        }
    }
}

impl crate::runtime::module_state::ModuleState {
    /// Take the LEAVE phasers attached to the innermost open import scope.
    pub(crate) fn take_import_scope_leave_phasers(&mut self) -> Vec<Value> {
        self.import_scope_stack
            .last_mut()
            .map(|scope| std::mem::take(&mut scope.leave_phasers))
            .unwrap_or_default()
    }
}

impl crate::runtime::control_state::ControlState {
    /// The handle `Variable.block` answers: an object of the type of the code
    /// that owns the declaration being applied (`Sub`, `Method`, ...), `Block`
    /// when the trait runs at the declaration itself.
    pub(crate) fn variable_block_handle(&self) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert(VARIABLE_BLOCK_MARK.to_string(), Value::TRUE);
        let owner = self
            .var_trait_site
            .as_ref()
            .map_or("Block", |site| site.owner.as_str());
        Value::make_instance(crate::symbol::Symbol::intern(owner), attrs)
    }
}
