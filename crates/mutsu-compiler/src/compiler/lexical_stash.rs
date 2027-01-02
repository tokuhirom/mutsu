//! Lexical pseudo-stashes (`MY::`, `LEXICAL::`, `OUTER::MY::`) compiled to
//! a fixed description of one scope frame — or, for `LEXICAL::`, of that
//! frame and every frame enclosing it (`OpCode::GetLexicalStash`).
use super::*;
use crate::value::V6E_PSEUDO_STASH;

impl Compiler {
    /// Emit a pseudo-stash for exactly one lexical frame when `name` is a
    /// literal `MY::`/`LEXICAL::` spelling, optionally preceded by one or more
    /// `OUTER::` prefixes. The ordinary runtime pseudo-stash path is backed by
    /// the flattened environment, which is intentionally broader than one
    /// lexical frame and therefore makes `MY::` leak enclosing variables.
    /// Whether `name` spells a lexical pseudo-stash (`MY::`/`LEXICAL::`,
    /// optionally behind `OUTER::` prefixes) — the stashes
    /// [`Self::emit_lexical_stash`] may compile to a fixed scope description.
    pub fn is_lexical_stash_name(name: &str) -> bool {
        let Some(mut remaining) = name.strip_suffix("::") else {
            return false;
        };
        while let Some(rest) = remaining.strip_prefix("OUTER::") {
            remaining = rest;
        }
        matches!(remaining, "MY" | "LEXICAL")
    }

    /// `CALLER::LEXICAL::` (and `CALLER::CALLER::LEXICAL::`, ...) written in a
    /// `for` body, statement-modifier or block form: the body is a Raku block
    /// whose caller is the scope that runs the loop, but mutsu compiles it
    /// inline in the routine's own frame, so a frame-level `CALLER` would skip
    /// that scope (#21524). Each `CALLER::` that only steps out of such a
    /// body becomes a step within this frame: the spelling with those levels
    /// dropped (`LEXICAL::` once they all are). `None` when nothing changes.
    /// Only the `LEXICAL` forms are rewritten: `CALLER::<$x>` reaches dynamic
    /// variables only, which a frame-local view would not check.
    // Cost: O(n) at compile time, n = bytes of `name`.
    pub fn block_relative_caller_stash(&self, name: &str) -> Option<String> {
        if self.callframe_block_depth == 0 {
            return None;
        }
        let mut rest = name.strip_suffix("LEXICAL::")?;
        let mut callers = 0usize;
        while let Some(r) = rest.strip_prefix("CALLER::") {
            rest = r;
            callers += 1;
        }
        if !rest.is_empty() || callers == 0 {
            return None;
        }
        let inlined = callers.min(self.callframe_block_depth as usize);
        Some(format!("{}LEXICAL::", "CALLER::".repeat(callers - inlined)))
    }

    /// Compiles the target of an adverbed subscript (`::<$x>:exists`). `::`
    /// sees every enclosing scope, as `LEXICAL::` does.
    pub fn compile_adverb_target(&mut self, target: &Expr) {
        match target {
            Expr::PseudoStash(stash) if stash == "::" => {
                self.compile_expr(&Expr::PseudoStash("LEXICAL::".to_string()));
            }
            _ => self.compile_expr(target),
        }
    }

    /// With the target of an adverbed subscript and its key on the stack:
    /// `::` and `LEXICAL::` hold the setting's names too (`::<Int>:exists`).
    pub fn complete_adverb_target(&mut self, target: &Expr) {
        if let Expr::PseudoStash(stash) = target
            && matches!(stash.as_str(), "::" | "LEXICAL::")
        {
            let name_idx = self.code.add_constant(Value::str(stash.clone()));
            self.code.emit(OpCode::CompletePseudoStash(name_idx));
        }
    }

    pub fn emit_lexical_stash(&mut self, name: &str) -> bool {
        let Some(stash_name) = name.strip_suffix("::") else {
            return false;
        };
        let mut remaining = stash_name;
        let mut depth = 0usize;
        while let Some(rest) = remaining.strip_prefix("OUTER::") {
            depth += 1;
            remaining = rest;
        }
        // A bare `OUTER::` is the pad one scope out, `OUTER::MY::`.
        if remaining == "OUTER" {
            depth += 1;
            remaining = "MY";
        }
        if !matches!(remaining, "MY" | "LEXICAL") {
            return false;
        }

        let steps_out = depth;
        if depth > 0 {
            depth = self.written_outer_depth("", depth);
        }
        let scopes = self.full_scope_chain();
        let Some(target_index) = scopes.len().checked_sub(depth + 1) else {
            return false;
        };
        let target = &scopes[target_index];
        let is_lexical = remaining == "LEXICAL";
        // `MY::` is the target frame alone. `LEXICAL::` is every lexical
        // visible from it (#10858): the target frame and each frame enclosing
        // it, an inner declaration shadowing an outer one of the same name.
        let outermost = if is_lexical { 0 } else { target_index };
        let mut seen: HashSet<&str> = HashSet::new();
        let mut entries: Vec<Value> = Vec::new();
        let mut body_entries = Vec::new();
        // The statement of a class or role body is compiled in a scope of its
        // own, whose names are the body's.
        if !is_lexical && depth == 0 && target.type_body.is_none() {
            body_entries.extend(self.type_body_right_here().map(type_body_entries));
        }
        for frame_index in (outermost..=target_index).rev() {
            let frame_depth = depth + (target_index - frame_index);
            // A name of a type body lives with the type: no slot or cell has it.
            if scopes[frame_index].type_body.is_some() {
                let mut own = type_body_entries(&scopes[frame_index]);
                own.retain_mut(|(_, name, read)| {
                    let nearer = scopes[frame_index + 1..]
                        .iter()
                        .any(|scope| scope.declares(name) || scope.declares_body_term(name));
                    if nearer && !is_lexical && depth > 0 && is_plain_variable(name) {
                        *read = outer_variable(name, steps_out);
                        return true;
                    }
                    !nearer && !seen.contains(name.as_str())
                });
                body_entries.push(own);
                seen.extend(scopes[frame_index].keys().map(String::as_str));
                continue;
            }
            // Sorted: a scope is a hash map, and the order reaches the spec
            // constant, which a precompiled entry must reproduce byte for
            // byte (`MUTSU_PRECOMP_VERIFY`, #21347).
            let mut names: Vec<&String> = scopes[frame_index].keys().collect();
            names.sort_unstable();
            for var_name in names {
                // The `self` term is no lexical; `$self` is `LEX_SELF`
                // (ADR-0061), which displays as `$self`.
                if var_name == "self" {
                    continue;
                }
                if !seen.insert(var_name.as_str()) {
                    continue;
                }
                let slot =
                    match lex_scope::resolve_outer(&scopes, &self.local_map, var_name, frame_depth)
                    {
                        lex_scope::OuterResolution::Read { slot, .. } => slot,
                        lex_scope::OuterResolution::NotDeclared => None,
                    };
                // A read by name would find a nearer variable, or a caller's,
                // where an enclosing frame holds the variable.
                if (slot.is_none() || frame_index < self.enclosing_scopes.len())
                    && !is_lexical
                    && frame_depth > 0
                    && is_plain_variable(var_name)
                {
                    body_entries.push(vec![(
                        Self::lexical_stash_display_name(var_name),
                        var_name.clone(),
                        outer_variable(var_name, steps_out),
                    )]);
                    continue;
                }
                entries.push(Value::array(vec![
                    Value::str(Self::lexical_stash_display_name(var_name)),
                    Value::str(var_name.clone()),
                    Value::int(frame_depth as i64),
                    Value::int(slot.map_or(-1, |slot| slot as i64)),
                ]));
            }
            // The pad holds a variable from the scope's start, so the ones
            // declared further down are in it with their defaults (#25198).
            let mut later: Vec<(&str, Option<&str>)> = scopes[frame_index]
                .declared_later()
                .filter(|(name, _)| self.is_listed_ahead(name))
                .collect();
            later.sort_unstable();
            for (name, ty) in later {
                if !seen.insert(name) {
                    continue;
                }
                entries.push(Value::array(vec![
                    Value::str(Self::lexical_stash_display_name(name)),
                    Value::str(name.to_string()),
                    Value::int(frame_depth as i64),
                    Value::int(crate::opcode::LEXICAL_STASH_LATER_SLOT),
                    self.unset_variable_value(name, ty),
                ]));
            }
        }
        // The variable the statement being compiled declares is in the pad
        // already (#15607) -- the declaring scope's pad only, not that of a
        // block nested in the initializer (#20875).
        if depth == 0
            && !is_lexical
            && let Some((name, declaring_scope)) = &self.decl_in_flight
            && *declaring_scope == target_index
            && !seen.contains(name.as_str())
        {
            entries.push(Value::array(vec![
                Value::str(Self::lexical_stash_display_name(name)),
                Value::str(name.clone()),
                Value::int(0),
                Value::int(-1),
            ]));
        }
        if let Some(local_index) = target_index.checked_sub(self.enclosing_scopes.len()) {
            let level = local_index + 1;
            for &(_, name) in self
                .scope_routine_decls
                .iter()
                .chain(&self.scope_rule_decls)
                .filter(|&&(decl_level, _)| decl_level == level)
            {
                let key = format!("&{}", name.resolve());
                if !target.contains_key(&key) {
                    entries.push(Value::array(vec![
                        Value::str(key.clone()),
                        Value::str(key),
                        Value::int(depth as i64),
                        Value::int(crate::opcode::LEXICAL_STASH_ROUTINE_SLOT),
                    ]));
                }
            }
        }
        // A unit that exports a routine holds its `EXPORT` package in its
        // root scope (#13854).
        if self.unit_exports_routine
            && target_index == self.enclosing_scopes.len() + self.unit_root_scope
            && !seen.contains("EXPORT")
        {
            entries.push(Value::array(vec![
                Value::str("EXPORT".to_string()),
                Value::str("EXPORT".to_string()),
                Value::int(depth as i64),
                Value::int(crate::opcode::LEXICAL_STASH_EXPORT_SLOT),
            ]));
        }
        // Every routine and every compilation unit's mainline declares `$/`,
        // `$!` and `$¢` in its outermost frame (rakudo's `MY::` of a sub,
        // method or mainline lists them; a bare block or pointy block does
        // not). They are read by name, so the frame's current match/error
        // shows, `Nil` until something sets it (#17674).
        let root_index = self.enclosing_scopes.len() + self.unit_root_scope;
        let declares_specials = self.is_routine || !self.in_lexical_scope;
        if declares_specials && (outermost..=target_index).contains(&root_index) {
            let root_depth = depth + (target_index - root_index);
            for (display, name) in [("$!", "!"), ("$/", "/"), ("$¢", "¢")] {
                if seen.contains(name) || seen.contains(display) {
                    continue;
                }
                entries.push(Value::array(vec![
                    Value::str(display.to_string()),
                    Value::str(name.to_string()),
                    Value::int(root_depth as i64),
                    Value::int(-1),
                ]));
            }
        }
        let mut body_reads = Vec::new();
        for (display, name, read) in body_entries.into_iter().flatten() {
            entries.push(Value::array(vec![
                Value::str(display.clone()),
                Value::str(name),
                Value::int(0),
                Value::int(crate::opcode::LEXICAL_STASH_STACKED_SLOT),
            ]));
            body_reads.push((display, read));
        }
        // A keyed read (`MY::<$x>`) needs only the key's entry, when the pad
        // has one; otherwise every entry, as the plain stash.
        let mut keyed_read = false;
        if let Some(key) = self.lexical_stash_key_filter.as_deref() {
            let keyed: Vec<Value> = entries
                .iter()
                .filter(|entry| match entry.view() {
                    crate::value::ValueView::Array(parts, _) => parts.items().first().is_some_and(|display| {
                        matches!(display.view(), crate::value::ValueView::Str(d) if d.as_str() == key)
                    }),
                    _ => false,
                })
                .cloned()
                .collect();
            if !keyed.is_empty() {
                body_reads.retain(|(display, _)| display == key);
                entries = keyed;
                keyed_read = true;
            }
        }
        let key_filter = self.lexical_stash_key_filter.take();
        for (_, read) in &body_reads {
            self.compile_expr(read);
        }
        self.lexical_stash_key_filter = key_filter;
        let spec_idx = self.code.add_constant(Value::array(entries));
        // `LEXICAL::` is every lexical visible from the frame, so its routines
        // are all the visible ones; only `MY::` is narrowed to the frame's own.
        let routines = if keyed_read {
            crate::opcode::LexicalStashRoutines::Keyed
        } else if is_lexical {
            crate::opcode::LexicalStashRoutines::All
        } else {
            self.lexical_stash_routines(target_index)
        };
        self.code
            .emit(OpCode::GetLexicalStash { spec_idx, routines });
        true
    }

    /// Emit a keyed read of the innermost pad for a bare `MY::Name`, and
    /// for a 6.e `$MY::x` whose variable is missing from that pad. The
    /// keyed read handles each revision's missing-symbol result.
    // Cost: O(|name|) at compile time.
    pub fn emit_my_stash_read(&mut self, sigil: &str, name: &str) -> bool {
        let Some(bare) = name.strip_prefix("MY::") else {
            return false;
        };
        if bare.is_empty()
            || bare.contains("::")
            || (!sigil.is_empty()
                && !super::compile_inputs::current_language_version_starts_with("6.e"))
        {
            return false;
        }
        // The pad's own key for the symbol: a scalar's is its bare name.
        let pad_key = if sigil == "$" {
            bare.to_string()
        } else {
            format!("{sigil}{bare}")
        };
        if !sigil.is_empty() && self.innermost_pad_declares(&pad_key) {
            return false;
        }
        self.compile_expr(&Expr::Index {
            target: Box::new(Expr::PseudoStash("MY::".to_string())),
            index: Box::new(Expr::Literal(crate::ast::Literal::str(format!(
                "{sigil}{bare}"
            )))),
            is_positional: false,
            spelling: Default::default(),
        });
        true
    }

    /// What a 6.e `&MY::x` reads: the innermost scope's own `&x` variable, or
    /// that scope's routine `x`, which no enclosing scope's stands in for.
    /// `None` for any other name, and before 6.e.
    // Cost: O(|name| + n), n = names the innermost scope declares.
    pub(super) fn my_code_var(&self, name: &str) -> Option<Expr> {
        let bare = name.strip_prefix("MY::")?;
        if bare.is_empty()
            || bare.contains("::")
            || !super::compile_inputs::current_language_version_starts_with("6.e")
        {
            return None;
        }
        let own = format!("&{bare}");
        if self.innermost_pad_declares(&own) {
            return Some(Expr::CodeVar(bare.to_string()));
        }
        Some(Expr::Index {
            target: Box::new(Expr::PseudoStash("MY::".to_string())),
            index: Box::new(Expr::Literal(crate::ast::Literal::str(own))),
            is_positional: false,
            spelling: Default::default(),
        })
    }

    /// `expr` with the `@MY::x`, `%MY::x`, `@LEXICAL::x` or `%LEXICAL::x` it
    /// is, subscripts or calls a method on read through its own spelling:
    /// `@x` when the scope the stash names declares it, else the stash's
    /// element, which is missing. `None` for any other expression.
    // Cost: O(1) for another expression; else O(s * n), s = scopes, n = names
    // each declares, plus a copy of `expr`.
    pub(super) fn resolve_pad_container(&self, expr: &Expr) -> Option<Expr> {
        let mut resolved = match expr {
            Expr::ArrayVar(_) | Expr::HashVar(_) => return self.pad_container(expr),
            Expr::Index { target, .. }
            | Expr::MethodCall { target, .. }
            | Expr::IndexAssign { target, .. }
                if spells_pad_container(target) =>
            {
                expr.clone()
            }
            _ => return None,
        };
        if let Expr::Index { target, .. }
        | Expr::MethodCall { target, .. }
        | Expr::IndexAssign { target, .. } = &mut resolved
        {
            **target = self.pad_container(target)?;
        }
        Some(resolved)
    }

    /// [`Self::resolve_pad_container`] for the variable itself.
    // Cost: as `resolve_pad_container`.
    fn pad_container(&self, expr: &Expr) -> Option<Expr> {
        let (sigil, name) = match expr {
            Expr::ArrayVar(name) => ('@', name),
            Expr::HashVar(name) => ('%', name),
            _ => return None,
        };
        let (stash, bare) = pad_qualified(name)?;
        let own = format!("{sigil}{bare}");
        let declared = if stash == "MY::" {
            self.innermost_pad_declares(&own)
        } else {
            self.lexical_chain_declares(&own)
        };
        // One declared further down is read through its shared cell.
        if declared {
            let stored = match stash {
                "MY::" => None,
                _ => self.lexical_name_to_store(own.clone()),
            };
            let name = stored.as_deref().unwrap_or(&own);
            return Some(super::pseudo_stash_store::variable_named(name));
        }
        Some(Expr::Index {
            target: Box::new(Expr::PseudoStash(stash.to_string())),
            index: Box::new(Expr::Literal(crate::ast::Literal::str(own))),
            is_positional: false,
            spelling: Default::default(),
        })
    }

    /// Whether the innermost scope declares `pad_key` (a scalar's bare name,
    /// another variable's sigiled one).
    // Cost: O(n), n = names the innermost scope declares.
    pub(super) fn innermost_pad_declares(&self, pad_key: &str) -> bool {
        let Some(frame) = self.local_scopes.last().or(self.enclosing_scopes.last()) else {
            return false;
        };
        frame.all_declared_names().any(|n| n == pad_key)
    }

    /// `$MY::x` as an assignment or bind target names the innermost scope's
    /// own `$x` when that scope declares it, an `our $x` alias included:
    /// `$MY::a18 := $x` rebinds the lexical alias, as `$a18 := $x` does.
    /// Returns the plain spelling to store through, or `None`.
    // Cost: O(n), as `innermost_pad_declares`.
    /// `$LEXICAL::x` names the nearest lexical `$x`, the one the plain `$x`
    /// sees, so it is stored through that spelling too.
    pub fn my_pad_store_name<'a>(&self, name: &'a str) -> Option<&'a str> {
        // An array or a hash is known by its sigiled name.
        if let Some(sigil @ ('@' | '%')) = name.chars().next() {
            let (stash, bare) = pad_qualified(&name[1..])?;
            let own = Symbol::intern(&format!("{sigil}{bare}")).as_str();
            let declared = if stash == "MY::" {
                self.innermost_pad_declares(own)
            } else {
                self.lexical_chain_declares(own)
            };
            return declared.then_some(own);
        }
        if let Some(bare) = name.strip_prefix("LEXICAL::") {
            return (!bare.is_empty() && !bare.contains("::") && self.lexical_chain_declares(bare))
                .then_some(bare);
        }
        let bare = name.strip_prefix("MY::")?;
        (!bare.is_empty() && !bare.contains("::") && self.innermost_pad_declares(bare))
            .then_some(bare)
    }

    /// Whether any scope of this compilation's chain declares `pad_key`.
    // Cost: O(s * n), s = scopes, n = names each declares.
    fn lexical_chain_declares(&self, pad_key: &str) -> bool {
        self.enclosing_scopes
            .iter()
            .chain(self.local_scopes.iter())
            .any(|frame| frame.all_declared_names().any(|n| n == pad_key))
    }

    /// `$LEXICAL::x` read where a scope of this compilation declares `$x`:
    /// the plain `$x` read, the nearest lexical (#18742). Returns the plain
    /// spelling, or `None` to resolve the qualified name at run time.
    // Cost: O(s * n), as `lexical_chain_declares`.
    /// `$LEXICAL::A1::pies` names the member of the package the plain `A1`
    /// finds, the lexical one first, so it reads as `$A1::pies`.
    pub fn lexical_read_name<'a>(&self, name: &'a str) -> Option<&'a str> {
        let bare = name.strip_prefix("LEXICAL::")?;
        if bare.is_empty() {
            return None;
        }
        if let Some((package, _)) = bare.split_once("::") {
            return (self.lexical_types_in_scope.contains(package)
                || self.lexical_chain_declares(package))
            .then_some(bare);
        }
        self.lexical_chain_declares(bare).then_some(bare)
    }

    /// The variable spelling (`x`, `@a`, `*k`) a `$x`/`@a`/`$*k` stash key
    /// names, when it is a plain variable.
    // Cost: O(|key|).
    fn stash_key_var_name(key: &str) -> Option<String> {
        let sigil = key
            .chars()
            .next()
            .filter(|c| matches!(c, '$' | '@' | '%'))?;
        let rest = &key[1..];
        let ident = rest.strip_prefix('*').unwrap_or(rest);
        if !ident.starts_with(|c: char| c.is_alphabetic() || c == '_') || ident.contains("::") {
            return None;
        }
        Some(if sigil == '$' {
            rest.to_string()
        } else {
            key.to_string()
        })
    }

    /// `LEXICAL::<$x> := v` and the root `::<$x> := v` bind the variable the
    /// plain `$x` names (the nearest lexical, or the dynamic `$*x`), as
    /// `$x := v` does; the stash itself is only a view of the pads. Emits
    /// that bind and returns true when `target`/`index`/`value` spell one.
    pub fn emit_lexical_stash_bind(&mut self, target: &Expr, index: &Expr, value: &Expr) -> bool {
        let (Expr::PseudoStash(stash), Expr::Literal(lit), Expr::IndexBindValue(rhs)) =
            (target, index, value)
        else {
            return false;
        };
        if !matches!(stash.as_str(), "::" | "LEXICAL::") {
            return false;
        }
        let Some(name) = lit.as_str().and_then(Self::stash_key_var_name) else {
            return false;
        };
        if !name.starts_with('*') && !self.lexical_chain_declares(&name) {
            return false;
        }
        self.compile_expr(&Expr::AssignExpr {
            name,
            expr: rhs.clone(),
            is_bind: true,
        });
        true
    }

    /// `CORE::v6c::Name` (also `v6d`, `v6e`): the setting of one language
    /// revision. Its `CORE-SETTING-REV` is that revision's letter, and its
    /// `PseudoStash` is that revision's class: 6.e redefines it (a miss
    /// fails), while 6.d has none of its own and so names 6.c's. Any other
    /// name is the core one. Emits the name and returns true for such a
    /// spelling.
    // Cost: O(|name|) at compile time.
    pub fn emit_core_revision_name(&mut self, name: &str) -> bool {
        let Some(rest) = name.strip_prefix("CORE::v6") else {
            return false;
        };
        let mut chars = rest.chars();
        let (Some(rev @ ('c' | 'd' | 'e')), Some(':'), Some(':')) =
            (chars.next(), chars.next(), chars.next())
        else {
            return false;
        };
        let member = &rest[3..];
        if member.is_empty() || member.contains("::") {
            return false;
        }
        let value = match member {
            "CORE-SETTING-REV" => Value::str(rev.to_string()),
            "PseudoStash" if rev == 'e' => Value::package(Symbol::intern(V6E_PSEUDO_STASH)),
            _ => {
                self.compile_expr(&Expr::BareWord(format!("CORE::{member}")));
                return true;
            }
        };
        let idx = self.code.add_constant(value);
        self.code.emit(OpCode::LoadConst(idx));
        true
    }

    /// A bare word behind two or more pseudo-packages (`CORE::UNIT::True`,
    /// `OUTER::OUTER::…::True`) names the symbol the pseudo-package chain
    /// finds: `CORE::UNIT::<True>`. However far the chain reaches past the
    /// outermost scope or caller, the read misses quietly instead of dying
    /// ("no guts spillage", roast pseudo-6e). Emits that read and returns
    /// true for such a spelling.
    // Cost: O(s) at compile time, s = `::` segments of `name`.
    pub fn emit_pseudo_chain_bareword(&mut self, name: &str) -> bool {
        let Some((prefix, last)) = name.rsplit_once("::") else {
            return false;
        };
        let mut segments = prefix.split("::");
        let all_pseudo = segments
            .clone()
            .all(crate::compile_shared::is_pseudo_package_name);
        if last.is_empty() || !all_pseudo || segments.nth(1).is_none() {
            return false;
        }
        self.compile_expr(&Expr::Index {
            target: Box::new(Expr::PseudoStash(format!("{prefix}::"))),
            index: Box::new(Expr::Literal(crate::ast::Literal::str(last.to_string()))),
            is_positional: false,
            spelling: Default::default(),
        });
        true
    }

    /// Emit `CORE::<key>`: the setting's entry under `key` (a `&name`
    /// routine), or Nil.
    // Cost: one keyed pseudo-stash read.
    pub fn emit_core_stash_read(&mut self, key: &str) {
        self.compile_subscript_index(&Expr::Literal(crate::ast::Literal::str(key.to_string())));
        let name_idx = self.code.add_constant(Value::str("CORE::".to_string()));
        self.code.emit(OpCode::GetPseudoStashKeyed(name_idx));
    }

    /// With the value of a lexical lookup of the routine `key` (`&name`) on
    /// the stack, replace a Nil by the setting's routine of that name: the
    /// lexical scopes `LEXICAL::` and `OUTERS::` see end in CORE.
    // Cost: O(1) when found; otherwise one keyed pseudo-stash read.
    pub fn emit_core_routine_fallback(&mut self, key: &str) {
        self.code.emit(OpCode::Dup);
        let found = self.code.emit(OpCode::JumpIfNotNil(0));
        self.code.emit(OpCode::Pop);
        self.code.emit(OpCode::Pop);
        self.emit_core_stash_read(key);
        let end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(found);
        self.code.emit(OpCode::Pop);
        self.code.patch_jump(end);
    }

    /// Whether a stash lists `name` before its declaration is reached: not a
    /// variable the compiler makes, nor the one being declared, which has its
    /// own entry.
    // Cost: O(|name|).
    fn is_listed_ahead(&self, name: &str) -> bool {
        !is_compiler_made(name)
            && self
                .decl_in_flight
                .as_ref()
                .is_none_or(|(declared, _)| declared != name)
    }

    /// What the variable `name`, declared with the type `ty`, holds before its
    /// declaration has run.
    // Cost: O(|ty|).
    fn unset_variable_value(&self, name: &str, ty: Option<&str>) -> Value {
        match name.as_bytes().first() {
            // The read makes the aggregate.
            Some(b'@' | b'%') => return Value::NIL,
            Some(b'&') => return Value::package(Symbol::intern("Callable")),
            _ => {}
        }
        if crate::term_names::term_spelling(name).is_some() {
            return Value::package(Symbol::intern("Mu"));
        }
        let Some(ty) = ty else {
            return Value::package(crate::symbol::wk::any());
        };
        if let Some(Expr::Literal(zero)) = self.native_default_expr_for_constraint(ty) {
            return zero.to_value();
        }
        let (base, _) = crate::value::missing_param::strip_type_smiley(ty);
        Value::package(Symbol::intern(base))
    }

    /// The key a pseudo-stash lists the scope-frame entry `var_name` under.
    fn lexical_stash_display_name(var_name: &str) -> String {
        if let Some(term) = crate::term_names::term_spelling(var_name) {
            // A sigil-less constant is listed under its spelling (#9962).
            term.to_string()
        } else if var_name.starts_with(['$', '@', '%', '&']) {
            var_name.to_string()
        } else {
            format!("${var_name}")
        }
    }

    /// [`Self::note_scope_routine`] for a declaration that can be a `multi`.
    // Cost: O(d), d = the active scopes' routines.
    pub(super) fn note_scope_sub(&mut self, name: Symbol, multi: bool) {
        self.note_scope_routine(name);
        let decl = (self.declaring_level(), name);
        if multi && !self.scope_multi_decls.contains(&decl) {
            self.scope_multi_decls.push(decl);
        }
    }

    /// The level of the scope whose declarations are compiled now: one about to
    /// be entered when its frame is still pending (a `for` body hoists its
    /// routines before its frame is pushed).
    // Cost: O(1).
    pub(super) fn declaring_level(&self) -> usize {
        self.local_scopes.len() + usize::from(self.pending_scope_frame.is_some())
    }

    /// Note that the innermost scope frame declares the routine `name`.
    pub fn note_scope_routine(&mut self, name: Symbol) {
        let level = self.declaring_level();
        if !self.scope_routine_decls.contains(&(level, name)) {
            self.scope_routine_decls.push((level, name));
        }
        let open = self.local_scopes.last_mut().map(std::rc::Rc::make_mut);
        if let Some(frame) = self.pending_scope_frame.as_mut().or(open) {
            frame.note_routine(name);
        }
    }

    /// Note that the innermost scope frame declares the `my regex` `name`.
    // Cost: O(d), d = the active scopes' rules.
    pub(super) fn note_scope_rule(&mut self, name: Symbol) {
        let decl = (self.local_scopes.len(), name);
        if !self.scope_rule_decls.contains(&decl) {
            self.scope_rule_decls.push(decl);
        }
    }

    /// Note that the innermost scope frame holds a statement that opens a
    /// run-time import scope (`Compiler::opens_import_scope`: a `use`, `need`,
    /// `import`, `no` or `require`) of its own (see
    /// [`Self::import_scope_levels`]).
    pub fn note_import_in_scope(&mut self) {
        let level = self.local_scopes.len();
        if self.import_scope_levels.last() != Some(&level) {
            self.import_scope_levels.push(level);
        }
    }

    /// Which routines the pad at `target_index` of the full scope chain holds
    /// besides its baked entries. A compunit's own root (or a scope of an
    /// enclosing compilation) sees every visible routine. Any other frame of
    /// this compilation — a nested block, or the top-level pad of a routine or
    /// closure body ([`Self::in_lexical_scope`], #10849) — holds only its own
    /// declarations, which are baked `&name` entries already, and the imports
    /// of its own `use`s (a body with a `use` runs inside an `ImportScope`).
    fn lexical_stash_routines(&self, target_index: usize) -> crate::opcode::LexicalStashRoutines {
        use crate::opcode::LexicalStashRoutines;
        let unit_root = self.enclosing_scopes.len() + self.unit_root_scope;
        if target_index < unit_root || (target_index == unit_root && !self.in_lexical_scope) {
            return LexicalStashRoutines::All;
        }
        let level = target_index - self.enclosing_scopes.len() + 1;
        if !self.import_scope_levels.contains(&level) {
            return LexicalStashRoutines::None;
        }
        let skip = self
            .import_scope_levels
            .iter()
            .filter(|&&deeper| deeper > level)
            .count() as u32;
        LexicalStashRoutines::OwnImports { skip }
    }
}

/// The variable `name` of the scope `steps` times `OUTER::` out.
// Cost: O(|name| + steps).
fn outer_variable(name: &str, steps: usize) -> Expr {
    let sigil = name.len() - name.trim_start_matches(['@', '%']).len();
    let (sigil, bare) = name.split_at(sigil);
    super::pseudo_stash_store::variable_named(&format!("{sigil}{}{bare}", "OUTER::".repeat(steps)))
}

/// Whether `name` is an ordinary scalar, array or hash: no routine, term,
/// dynamic or special variable.
// Cost: O(|name|).
fn is_plain_variable(name: &str) -> bool {
    !is_compiler_made(name)
        && name != "_"
        && name
            .trim_start_matches(['@', '%'])
            .starts_with(|c: char| c.is_alphabetic() || c == '_')
}

/// Whether the variable `name` is one the compiler makes.
// Cost: O(|name|).
fn is_compiler_made(name: &str) -> bool {
    name.trim_start_matches(['$', '@', '%', '&'])
        .starts_with("__")
}

/// What the class or role body of `scope` declares, sorted: the key a stash
/// lists it under, its name in the scope, and the expression that reads it.
// Cost: O(n log n), n = the names.
fn type_body_entries(scope: &lex_scope::ScopeFrame) -> Vec<(String, String, Expr)> {
    let terms = scope
        .body_terms
        .iter()
        .map(|term| term.name.as_str())
        .chain(
            scope
                .future_sigilless()
                .map(|name| crate::term_names::term_spelling(name).unwrap_or(name)),
        )
        .map(|term| {
            let read = match term.strip_prefix('&') {
                Some(rule) => Expr::CodeVar(rule.to_string()),
                None => Expr::BareWord(term.to_string()),
            };
            (term.to_string(), term.to_string(), read)
        });
    let is_term = |name: &str| {
        crate::term_names::term_spelling(name).is_some()
            || scope.declares_body_term(name)
            || scope.future_sigilless().any(|term| term == name)
    };
    let variables = scope
        .keys()
        .filter(|name| !is_term(name) && !is_compiler_made(name))
        .map(|name| {
            let read = match name.strip_prefix('&') {
                Some(routine) => Expr::CodeVar(routine.to_string()),
                None => super::pseudo_stash_store::variable_named(name),
            };
            (
                Compiler::lexical_stash_display_name(name),
                name.clone(),
                read,
            )
        });
    let mut entries: Vec<_> = terms.chain(variables).collect();
    entries.sort_unstable_by(|a, b| a.0.cmp(&b.0));
    entries.dedup_by(|a, b| a.0 == b.0);
    entries
}

/// The stash and the variable `MY::x` / `LEXICAL::x` names.
// Cost: O(l), l = the length of the name.
fn pad_qualified(name: &str) -> Option<(&'static str, &str)> {
    let (stash, bare) = if let Some(bare) = name.strip_prefix("MY::") {
        ("MY::", bare)
    } else {
        ("LEXICAL::", name.strip_prefix("LEXICAL::")?)
    };
    (!bare.is_empty() && !bare.contains("::")).then_some((stash, bare))
}

/// Whether `expr` is an array or hash variable qualified by its scope.
// Cost: O(l), l = the length of the name.
fn spells_pad_container(expr: &Expr) -> bool {
    matches!(expr, Expr::ArrayVar(name) | Expr::HashVar(name) if pad_qualified(name).is_some())
}
