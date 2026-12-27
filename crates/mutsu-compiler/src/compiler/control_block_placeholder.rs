//! The placeholder rules of the bare-block lowering (`control_block.rs`): the
//! one part of it that is genuinely position-specific (ADR-0048 D3/D6).

use super::*;
use crate::ast::placeholder_names::plain_name_declaration;
use crate::compiler::control_block::BlockPosition;

impl Compiler {
    /// The placeholder rules, which are the one part of the lowering that is
    /// genuinely position-specific (ADR-0048 D3/D6). Returns true when a fatal
    /// die was emitted and the body must not be compiled at all.
    pub(super) fn emit_block_placeholder_gate(
        &mut self,
        stmts: &[Stmt],
        position: BlockPosition,
    ) -> bool {
        match position {
            BlockPosition::Statement => self.emit_statement_block_placeholder_gate(stmts),
            // Statements the parser made (`(temp $x) = @_`) are no block: what
            // they read belongs to the block around them, which judges it.
            BlockPosition::Value {
                origin: crate::ast::DoBlockOrigin::Desugar,
                ..
            } => false,
            BlockPosition::Value { .. } => self.emit_value_block_placeholder_gate(stmts),
        }
    }

    fn emit_statement_block_placeholder_gate(&mut self, stmts: &[Stmt]) -> bool {
        // Check for placeholder conflicts in blocks. Use the *shallow*
        // collector: a placeholder belongs to its innermost enclosing block, so
        // placeholders nested inside an inner closure (`{ my $a; { $^a } }`)
        // must NOT be attributed to this block and falsely flagged as
        // redeclaring this block's `my $a`.
        if self.emit_placeholder_conflict_die(stmts) {
            return true;
        }
        // ADR-0048 D3/D6: a bare `{ ... }` STATEMENT is a Block raku invokes
        // with ZERO arguments, so a placeholder it declares is that block's own
        // unsatisfied parameter -- `{ $^c }` dies with "Too few positionals
        // passed; expected 1 argument but got 0".
        //
        // Two shapes are NOT such a block. A SYNTHESIZED body -- an
        // `if`/`while`/`loop` branch the compile sites re-wrap in `Stmt::Block`
        // -- is not a block of its own; `synthetic_block_body` marks those, so
        // peek it here rather than consuming it (it is taken by
        // `compile_block_construct` as `is_bare`). And a statement MODIFIER's
        // modified statement (`{ $a = $^x } unless 0`) IS this construct's own
        // block, supplied the modifier's value -- see `is_construct_body_block`.
        !self.synthetic_block_body
            && !self.is_construct_body_block(stmts)
            && self.emit_inlined_body_placeholder_binds(stmts, ArgSupply::None)
    }

    /// Emit the error of a block whose own placeholder conflicts with another
    /// name in it (`{ my $a; $^a }`), and return true when there is one.
    // Cost: O(n), n = size of `stmts`.
    fn emit_placeholder_conflict_die(&mut self, stmts: &[Stmt]) -> bool {
        let placeholders = crate::ast::collect_placeholders_shallow(stmts);
        if placeholders.is_empty() {
            return false;
        }
        let Some(err_val) = self.check_placeholder_conflicts(&placeholders, stmts) else {
            return false;
        };
        self.emit_compile_error_die(err_val);
        true
    }

    /// For a bare `{ ... }` in the value position of a body: when it wants an
    /// argument, emit the error of running it without one and return true.
    // Cost: O(n), n = size of `body`.
    pub(super) fn tail_block_wants_argument(&mut self, body: &[Stmt]) -> bool {
        !self.is_construct_body_block(body)
            && self.emit_inlined_body_placeholder_binds(body, ArgSupply::None)
    }

    fn emit_value_block_placeholder_gate(&mut self, body: &[Stmt]) -> bool {
        // A `do {}` block does not take a signature, so a placeholder variable
        // used directly inside it cannot be captured -> X::Placeholder::Block.
        // Exception: inside a method, the legacy argument variable `%_` refers
        // to the method's implicit `*%_` slurpy and is valid here. `@_` is NOT
        // exempted: `raku` only auto-adds `*%_` to a method, never `*@_` —
        // referencing `@_` anywhere in a method body (directly or nested in a
        // `do {}`) is a compile-time error there too (`raku -e 'class A {
        // method m { @_.raku.say } }'` => "Placeholder variables (eg. @_)
        // cannot be used in a method. Please specify an explicit signature").
        // Pin: t/placeholder-named-in-method-do.t.
        // Exception: a placeholder that is already a bound parameter of the
        // ENCLOSING block — its local exists in `local_map` — is attached, not
        // stray. The chained-comparison desugar (`{ 0 <= $^p <= 5 }`) wraps the
        // body in a compiler-generated DoBlock inside the very AnonSubParams
        // that owns `^p`; dying here broke every subset/where written that way
        // (Cro::Core's `Cro::Port`). Pin: t/subset-where-placeholder-chain.t.
        let Some(ph) = crate::ast::collect_undeclared_placeholders(body)
            .into_iter()
            .find(|ph| {
                if self.placeholder_is_outer_slurpy(ph) {
                    return false;
                }
                // A CARET placeholder (`$^p`) already bound as the enclosing
                // block's parameter is attached, not stray: the local exists in
                // `local_map` (same-compiler case), or the interpret-path caller
                // bound it in env and seeded `prebound_placeholder_params`
                // (re-entrant block eval — `call_sub_value` → `eval_block_value`
                // re-compiles the body alone). The `%_`/`@_` implicit slurpies
                // keep the strict rule (only a METHOD provides them) — pin:
                // t/placeholder-named-in-method-do.t.
                let bare = ph.trim_start_matches(['$', '@', '%', '&']);
                let attached_caret = bare.starts_with('^')
                    && (self.local_map.contains_key(ph.as_str())
                        || self.local_map.contains_key(bare)
                        || self.prebound_placeholder_params.contains(bare));
                !attached_caret
            })
        else {
            return false;
        };
        let err = crate::method_signature_shared::placeholder_scope_error("block", &ph);
        let idx = self.code.add_constant(err);
        self.code.emit(OpCode::LoadConst(idx));
        self.code.emit(OpCode::Die {
            user_throw: false,
            list_arg: false,
        });
        true
    }

    /// A placeholder inside a regex code block (`/<?{ $^a }>/`) anywhere in
    /// the unit is one in a block that takes no signature: emit the
    /// `X::Placeholder::Block` die rakudo raises at compile time, ahead of
    /// every statement, and return true (mutsu#10542).
    // Cost: O(n), n = size of `stmts`' subtree plus its regex sources.
    pub(super) fn emit_regex_code_block_placeholder_die(&mut self, stmts: &[Stmt]) -> bool {
        let Some(ph) = crate::ast::regex_placeholders::find_regex_code_block_placeholder(stmts)
        else {
            return false;
        };
        let err = crate::method_signature_shared::placeholder_scope_error("block", &ph);
        let idx = self.code.add_constant(err);
        self.code.emit(OpCode::LoadConst(idx));
        self.code.emit(OpCode::Die {
            user_throw: false,
            list_arg: false,
        });
        true
    }

    /// A placeholder no signature can take, directly inside a `do`/`try`/
    /// `once`/`gather` body, a pointy block, a method or an attribute
    /// initializer anywhere in the unit, a routine body included: emit the die rakudo raises at compile time, ahead of
    /// every statement, and return true (#16303).
    // Cost: that of `find_stray_placeholder`.
    pub(super) fn emit_stray_block_placeholder_die(&mut self, stmts: &[Stmt]) -> bool {
        let Some(stray) = crate::ast::stray_placeholders::find_stray_placeholder(stmts) else {
            return false;
        };
        let err = stray_placeholder_error(stray);
        let idx = self.code.add_constant(err);
        self.code.emit(OpCode::LoadConst(idx));
        self.code.emit(OpCode::Die {
            user_throw: false,
            list_arg: false,
        });
        true
    }

    /// An attribute used in the mainline (`$!p = 1` outside a class): emit the
    /// `X::Syntax::NoSelf` die rakudo raises at compile time, ahead of every
    /// statement, and return true (#23519).
    // Cost: that of `mainline_attr_twigil`.
    pub(super) fn emit_mainline_attribute_die(&mut self, stmts: &[Stmt]) -> bool {
        let Some((variable, _)) = crate::ast::attr_twigils::mainline_attr_twigil(stmts) else {
            return false;
        };
        let mut attrs = std::collections::HashMap::new();
        let message = format!("Variable {variable} used where no 'self' is available");
        attrs.insert("message".to_string(), Value::str(message));
        attrs.insert("variable".to_string(), Value::str(variable));
        let err = Value::make_instance(crate::symbol::Symbol::intern("X::Syntax::NoSelf"), attrs);
        let idx = self.code.add_constant(err);
        self.code.emit(OpCode::LoadConst(idx));
        self.code.emit(OpCode::Die {
            user_throw: false,
            list_arg: false,
        });
        true
    }
}

/// The exception a stray placeholder is refused with.
// Cost: O(1).
fn stray_placeholder_error(stray: crate::ast::stray_placeholders::StrayPlaceholder) -> Value {
    let (class, placeholder, message) = stray.into_error();
    let mut attrs = std::collections::HashMap::new();
    // `X::AdHoc` holds its message as the payload.
    let text = if class == "X::AdHoc" {
        "payload"
    } else {
        "message"
    };
    attrs.insert(text.to_string(), Value::str(message));
    attrs.insert("placeholder".to_string(), Value::str(placeholder));
    Value::make_instance(crate::symbol::Symbol::intern(class), attrs)
}

/// The `X::Signature::Placeholder` for `placeholder` in code whose signature
/// is written out.
// Cost: O(1).
pub(super) fn signature_placeholder_error(placeholder: &str) -> Value {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert(
        "message".to_string(),
        Value::str(format!(
            "Placeholder variable '{placeholder}' cannot override existing signature"
        )),
    );
    attrs.insert(
        "placeholder".to_string(),
        Value::str(placeholder.to_string()),
    );
    Value::make_instance(
        crate::symbol::Symbol::intern("X::Signature::Placeholder"),
        attrs,
    )
}

impl Compiler {
    /// The `X::Redeclaration` of a placeholder `param` whose plain name `body`
    /// declares before it in the same scope (`{ my @a; @^a }`). Rakudo names the
    /// placeholder as the redeclared symbol and says what kind of
    /// redeclaration it is in `.postfix`, which the message repeats.
    // Cost: O(n), n = size of `body`.
    pub(super) fn placeholder_redeclaration(param: &str, body: &[Stmt]) -> Option<Value> {
        let (sigil, twigiled) = match param.as_bytes().first()? {
            b'@' | b'%' | b'&' => param.split_at(1),
            _ => ("", param),
        };
        let name = twigiled.strip_prefix(['^', ':'])?;
        let plain = format!("{sigil}{name}");
        // `{ $^a; my $a }` is only a worry: the variable hides the parameter.
        let declared = plain_name_declaration(body, param, &plain)?;
        if crate::ast::collect_placeholders_shallow(&body[..declared])
            .iter()
            .any(|seen| seen == param)
        {
            return None;
        }
        let shown = if sigil.is_empty() { "$" } else { sigil };
        let symbol = format!("{shown}{twigiled}");
        let postfix = "as a placeholder parameter";
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("symbol".to_string(), Value::str(symbol.clone()));
        attrs.insert("what".to_string(), Value::str("symbol".to_string()));
        attrs.insert("postfix".to_string(), Value::str(postfix.to_string()));
        attrs.insert(
            "message".to_string(),
            Value::str(format!("Redeclaration of symbol '{symbol}' {postfix}.")),
        );
        Some(Value::make_instance(
            Symbol::intern("X::Redeclaration"),
            attrs,
        ))
    }

    /// Emit the redeclaration error of a block run in place whose placeholder
    /// has a plain name the block declares, and return true when there is one.
    // Cost: O(p * n), p = placeholders of `body`, n = its size.
    pub(super) fn emit_placeholder_redeclaration_die(&mut self, body: &[Stmt]) -> bool {
        let redeclared = crate::ast::collect_placeholders_shallow(body)
            .iter()
            .find_map(|param| Self::placeholder_redeclaration(param, body));
        let Some(err) = redeclared else {
            return false;
        };
        self.emit_compile_error_die(err);
        true
    }

    fn emit_compile_error_die(&mut self, err: Value) {
        let idx = self.code.add_constant(err);
        self.code.emit(OpCode::LoadConst(idx));
        self.code.emit(OpCode::Die {
            user_throw: false,
            list_arg: false,
        });
    }
}
