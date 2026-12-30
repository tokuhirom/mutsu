//! The compile-time variable checks of an `EVAL`'d snippet: placeholders in
//! the mainline, and variables used without a declaration in scope.
//!
//! The undeclared-variable scan itself lives in `eval_var_scan.rs`.

use super::*;

/// rakudo's error for the attribute `variable` used where no `self` is.
// Cost: O(n), n = the length of `variable`.
pub(super) fn no_self_error(variable: String) -> RuntimeError {
    let mut attrs = ValueMap::default();
    let message = format!("Variable {variable} used where no 'self' is available");
    attrs.insert("message".to_string(), Value::str(message));
    attrs.insert("variable".to_string(), Value::str(variable));
    RuntimeError::typed("X::Syntax::NoSelf", attrs)
}

/// [`no_self_error`] as the refusal of a unit that uses `variable` in the
/// statement on `line`.
// Cost: O(n), n = the length of `variable`.
pub(super) fn no_self_error_at(variable: String, line: i64) -> RuntimeError {
    let mut error = no_self_error(variable);
    error.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
    error.set_line(usize::try_from(line).ok().filter(|&line| line > 0));
    error
}

impl Interpreter {
    /// An attribute the snippet's mainline uses (`EVAL '$!p = 1'`) is
    /// `X::Syntax::NoSelf`, unless the `EVAL` runs where a `self` is in scope.
    // Cost: O(n), n = size of the snippet; O(d) env probe when one is found.
    pub(crate) fn check_eval_mainline_attributes(
        &self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        let Some((variable, line)) = crate::ast::attr_twigils::mainline_attr_twigil(stmts) else {
            return Ok(());
        };
        if self.get_env_self().is_some() {
            return Ok(());
        }
        Err(no_self_error_at(variable, line))
    }

    /// Placeholder variables ($^x, @_, ...) used directly in the mainline are
    /// X::Placeholder::Mainline. This must take precedence over the undeclared
    /// check (otherwise `@_` would be reported as X::Undeclared).
    pub(crate) fn check_eval_mainline_placeholders(
        &self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        // A placeholder inside a regex code block takes no signature at all
        // (mutsu#10542).
        if let Some(ph) = crate::ast::regex_placeholders::find_regex_code_block_placeholder(stmts) {
            let mut attrs = ValueMap::default();
            attrs.insert("placeholder".to_string(), Value::str(ph.clone()));
            attrs.insert(
                "message".to_string(),
                Value::str(crate::ast::stray_placeholders::signatureless_block_message(&ph)),
            );
            return Err(RuntimeError::typed("X::Placeholder::Block", attrs));
        }
        // A placeholder directly in a signature-less `do`/`try`/`once`/`gather`
        // body or a pointy block, anywhere in the text (a routine body included),
        // is rejected when the text is compiled (#16303).
        use crate::ast::stray_placeholders::find_stray_placeholder;
        if let Some(stray) = find_stray_placeholder(stmts) {
            let (class, ph, message) = stray.into_error();
            let mut attrs = ValueMap::default();
            attrs.insert("placeholder".to_string(), Value::str(ph));
            // `X::AdHoc` holds its message as the payload.
            let text = if class == "X::AdHoc" { "payload" } else { "message" };
            attrs.insert(text.to_string(), Value::str(message.clone()));
            let mut err = RuntimeError::typed(class, attrs);
            err.message = message.into();
            err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
            return Err(err);
        }
        if let Some(ph) = crate::ast::collect_undeclared_placeholders(stmts)
            .into_iter()
            .next()
        {
            let mut attrs = ValueMap::default();
            attrs.insert("placeholder".to_string(), Value::str(ph.clone()));
            attrs.insert(
                "message".to_string(),
                Value::str(format!(
                    "Cannot use placeholder parameter {} outside of a sub or block",
                    ph
                )),
            );
            return Err(RuntimeError::typed("X::Placeholder::Mainline", attrs));
        }
        Ok(())
    }

    /// Reject a variable used where no declaration of it is in scope — in
    /// the snippet itself or in the caller's environment — as rakudo does at
    /// compile time (X::Undeclared, with "Did you mean" suggestions).
    // Cost: see `eval_var_scan::first_undeclared_var`.
    pub(crate) fn check_eval_undeclared_vars(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        // A slang action compiling a block of the importing unit (`meta-object`) cannot
        // see the unit's lexicals; the unit's own compile judges them (#17243).
        if super::slang_host::in_hook() {
            return Ok(());
        }
        // Code of a package that calls `EVAL` hands its own variables on.
        let class = self.frame_fixture_value(crate::symbol::wk::class_decl());
        let inside_package = !self.current_package_is_global_name() || class.is_some();
        self.check_scope_variables(stmts, inside_package)?;
        match super::eval_var_scan::first_undeclared_var(self, stmts) {
            Some((found, line)) => Err(undeclared_var_error(found, line)),
            None => Ok(()),
        }
    }

    /// Reject a `$?NAME` the language does not have (#24018), and a
    /// `$?MODULE`, `$?CLASS` or `$?ROLE` with no module, class or role around
    /// it (#23566), unless the code runs `inside_package`.
    /// A name that a `sub EXPORT` brought into the scope is a variable (#24545).
    // Cost: O(n), n = size of the unit's AST.
    pub(crate) fn check_scope_variables(
        &self,
        stmts: &[Stmt],
        inside_package: bool,
    ) -> Result<(), RuntimeError> {
        let Some(symbol) = crate::compiler::undeclared_scope_variable(stmts, inside_package, &|name| {
            self.env().contains_key(name)
        })
        else {
            return Ok(());
        };
        let name = symbol.trim_start_matches(['$', '@', '%', '&']);
        let sigil = match symbol.as_bytes().first() {
            Some(b'@') => "@",
            Some(b'%') => "%",
            Some(b'&') => "&",
            _ => "$",
        };
        let mut err = undeclared_var_error((sigil, name.to_string(), Vec::new()), 0);
        err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
        Err(err)
    }

    /// `failure`, which ended the parse of the unit `source`, or the variable
    /// that `check` finds undeclared in the statements ahead of it: rakudo
    /// judges a variable as it reads it (#25116).
    // Cost: O(n + s), n = size of the statements, s = length of `source`.
    pub(crate) fn undeclared_ahead_of_failure(
        &self,
        failure: RuntimeError,
        source: &str,
        check: impl Fn(&Self, &[Stmt]) -> Result<(), RuntimeError>,
    ) -> RuntimeError {
        let mut finished = crate::parser::unit_prefix::take();
        let whole_unit = finished.whole_unit;
        let failed_at = failure
            .parse_pos()
            .and_then(|pos| source.char_indices().map(|(at, _)| at).chain([source.len()]).nth(pos));
        let open = finished.with_open_blocks(source, failed_at);
        let Err(undeclared) = check(self, &finished.into_checked_form()) else {
            return open
                .and_then(|open| check(self, &open.into_checked_form()).err())
                .map(|undeclared| place_undeclared_variable(undeclared, Some(source)))
                .unwrap_or(failure);
        };
        // rakudo finds an undeclared term that a signature literal binds when
        // it runs, which the unit does not.
        if undeclared.exception.is_none() {
            return failure;
        }
        let undeclared = place_undeclared_variable(undeclared, Some(source));
        let char_at = |err: &RuntimeError| {
            err.parse_pos().or_else(|| {
                let start = super::type_name_place::line_offset(source, err.line()?);
                Some(source[..start].chars().count() + err.column()?.saturating_sub(1))
            })
        };
        // rakudo reports most errors of the checks of a whole unit at its end,
        // but a name declared twice and a stray `whenever` as it reads them. One
        // at the start of the unit is about the whole of it.
        let class = match failure.exception.as_deref().map(Value::view) {
            Some(ValueView::Instance { class_name, .. }) => class_name.as_str(),
            _ => "",
        };
        let at_once = !whole_unit
            || matches!(class, "X::Redeclaration" | "X::Comp::WheneverOutOfScope");
        let ahead = match (char_at(&failure), char_at(&undeclared)) {
            (Some(failed), Some(used)) => {
                failed < used && source.chars().take(failed).any(|c| !c.is_whitespace())
            }
            _ => whole_unit && failure.line() <= undeclared.line(),
        };
        let failed_first = at_once && ahead;
        if failed_first { failure } else { undeclared }
    }

    /// Reject a `:=` whose target is a lexical of the scope around the
    /// `EVAL` (`my $x; EVAL q[$x := 5]`), as rakudo does while compiling the
    /// `EVAL`: `X::Bind`, "Cannot use bind operator with this left-hand side".
    /// A constant or a `\t` of that scope is a term: `X::Bind::Rebind`.
    /// A bind to a variable the snippet declares itself is untouched.
    // Cost: see `eval_var_scan::first_outer_bind`.
    pub(crate) fn check_eval_outer_binds(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        let Some(target) = super::eval_var_scan::first_outer_bind(self, stmts) else {
            return Ok(());
        };
        if let Some(term) = target.strip_prefix('\\') {
            return Err(crate::parser::term_rebind_error(term).into());
        }
        let message = "Cannot use bind operator with this left-hand side";
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(message.to_string()));
        let mut err = RuntimeError::typed("X::Bind", attrs);
        err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
        Err(err)
    }

    /// Reject, at CHECK time, a variable the unit uses before its top level
    /// declares it (`sub f { $zz = 42 }; my $zz = 1`), as rakudo does
    /// (#12800). Without it a routine resolved the name at run time and
    /// wrote its caller's same-named lexical.
    // Cost: see `eval_var_scan::first_var_used_before_unit_declares`.
    pub(crate) fn check_routine_forward_vars(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        match super::eval_var_scan::first_var_used_before_unit_declares(self, stmts) {
            Some((found, line)) => {
                let mut err = undeclared_var_error(found, line);
                err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
                Err(err)
            }
            None => Ok(()),
        }
    }


}

/// The `X::Undeclared` for the variable `(sigil, name, suggestions)`, used in
/// the statement at `line` (0 when that is not known).
fn undeclared_var_error(
    (sigil, var_name, suggestions): super::eval_var_scan::Undeclared,
    line: i64,
) -> RuntimeError {
    if sigil == super::eval_var_scan::CALL_BEFORE_ASSIGNMENT {
        return crate::parser::infix_after_routine_error("=", line).into();
    }
    if sigil == super::eval_var_scan::UNBOUND_TERM {
        let mut err = RuntimeError::new(format!(
            "Lexical with name '{var_name}' does not exist in this frame"
        ));
        err.set_line(usize::try_from(line).ok().filter(|line| *line > 0));
        return err;
    }
    // A placeholder whose plain name its block has used before it.
    if let Some(plain) = var_name.strip_prefix(['^', ':']) {
        let (variable, placeholder) = (format!("{sigil}{plain}"), format!("{sigil}{var_name}"));
        let decl = suggestions.first().map_or("block", String::as_str);
        return crate::parser::non_placeholder_error(&variable, &placeholder, decl, line).into();
    }
    let symbol = format!("{}{}", sigil, var_name);
    let mut attrs = ValueMap::default();
    attrs.insert("name".to_string(), Value::str(symbol.clone()));
    attrs.insert("symbol".to_string(), Value::str(symbol.clone()));
    attrs.insert("what".to_string(), Value::str_from("Variable"));
    // `post` is the source text following the eject point. For a bare
    // undeclared variable reference, that is the symbol itself.
    attrs.insert("post".to_string(), Value::str(symbol.clone()));
    // `highexpect` is the list of additional things the parser was
    // still expecting at the eject point. For an undeclared variable
    // there is nothing else expected, so it is an empty list.
    attrs.insert("highexpect".to_string(), Value::array(vec![]));
    let message = crate::value::exception_message::undeclared_message("Variable", &symbol, &suggestions);
    attrs.insert(
        "suggestions".to_string(),
        Value::array(suggestions.into_iter().map(Value::str).collect()),
    );
    attrs.insert("message".to_string(), Value::str(message));
    let mut err = RuntimeError::typed("X::Undeclared", attrs);
    err.set_line(usize::try_from(line).ok().filter(|line| *line > 0));
    err
}

/// An undeclared variable the EVAL'd `source` uses is a compile error at
/// the variable (#20012): its `X::Undeclared` gets the `line` and the
/// excerpt around `<HERE>` (`pre`/`post`) of the name's first use (from the
/// line of its statement on, when the error knows it), and is
/// marked compile-time, so `builtin_eval` names the unit and `.gist` is
/// the `===SORRY!===` report. Any other error is returned as it is.
// Cost: O(s), s = length of `source`.
pub(crate) fn place_undeclared_variable(
    mut err: RuntimeError,
    source: Option<&str>,
) -> RuntimeError {
    let Some(source) = source else {
        return err;
    };
    let Some(ValueView::Instance {
        class_name,
        attributes,
        ..
    }) = err.exception.as_deref().map(Value::view)
    else {
        return err;
    };
    if class_name.as_str() == "X::Syntax::InfixInTermPosition" {
        return super::type_name_place::place_type_name(err, Some(source));
    }
    if class_name.as_str() != "X::Undeclared" || attributes.contains_key("pre") {
        return err;
    }
    let Some(symbol) = attributes.as_map().get(crate::sym!("symbol")).map(Value::to_string_value) else {
        return err;
    };
    let from = err.line().map_or(0, |line| super::type_name_place::line_offset(source, line));
    let used = first_use(&source[from..], &symbol).map(|at| from + at);
    // `$::x` is the variable `$x`.
    let qualified = || {
        let (sigil, name) = symbol.split_at_checked(1)?;
        first_use(source, &[sigil, "::", name].concat())
    };
    // `::?CLASS` reads `$?CLASS`; outside a class it is a symbol of its own.
    if used.is_none()
        && let Some(name) = symbol.strip_prefix("$?")
        && let written = format!("::?{name}")
        && let Some(at) = first_use(&source[from..], &written)
    {
        return no_such_symbol_error(&written, source, from + at);
    }
    let Some(at) = used.or_else(|| first_use(source, &symbol)).or_else(qualified) else {
        return err;
    };
    place_error(&mut err, source, at);
    err
}

/// Make `err` a compile-time error at the byte offset `at` of `source`: the
/// line and the excerpt around `<HERE>`.
// Cost: O(s), s = length of `source`.
pub(crate) fn place_error(err: &mut RuntimeError, source: &str, at: usize) {
    let Some(ValueView::Instance { attributes, .. }) = err.exception.as_deref().map(Value::view)
    else {
        return;
    };
    let line = 1 + source[..at].matches('\n').count();
    let at = super::undeclared_place::shown(source, at);
    let pos = source[..at].chars().count();
    let (pre, post) = crate::source_excerpt::prepost_of_pos(source, pos);
    attributes.store_through_container("line", Value::int(line as i64));
    attributes.store_through_container("pos", Value::int(pos as i64));
    attributes.store_through_container("pre", Value::str(pre));
    attributes.store_through_container("post", Value::str(post));
    attributes.store_through_container("is-compile-time", Value::TRUE);
    err.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
    err.set_line(Some(line));
    let line_start = source[..at].rfind('\n').map_or(0, |nl| nl + 1);
    let column = source[line_start..at].chars().count() + 1;
    err.set_column(Some(column));
    // The end of the line before: `say 1,` and the variable on the next one.
    let shown = 1 + source[..at].matches('\n').count();
    if shown != line {
        err.set_echo_position(shown, column);
    }
    err.set_parse_pos(pos);
}

/// The `X::NoSuchSymbol` of the term `symbol` (`::?CLASS`) at the byte offset
/// `at` of `source`.
// Cost: O(s), s = length of `source`.
fn no_such_symbol_error(symbol: &str, source: &str, at: usize) -> RuntimeError {
    let mut attrs = ValueMap::default();
    attrs.insert("symbol".to_string(), Value::str(symbol.to_string()));
    attrs.insert(
        "message".to_string(),
        Value::str(format!("No such symbol '{symbol}'")),
    );
    let mut err = RuntimeError::typed("X::NoSuchSymbol", attrs);
    place_error(&mut err, source, at);
    err
}

/// The byte offset of the first use of the variable `symbol` (`$nope`) in
/// `source`: an occurrence not continued by a name character.
// Cost: O(s), s = length of `source`.
fn first_use(source: &str, symbol: &str) -> Option<usize> {
    source.match_indices(symbol).map(|(at, _)| at).find(|&at| {
        !source[at + symbol.len()..]
            .chars()
            .next()
            .is_some_and(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'')
    })
}
