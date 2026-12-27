//! Where a user `infix:<{>` may be taken: rakudo's `$*GOAL` of `'{'` and
//! `'endargs'`.
//!
//! rakudo's `infixstopper` ends an expression at a `{` while the expression is
//! a control statement's header (`if 1 {`) or a call's arguments (`say 1 {`).
//! Everywhere else a declared `infix:<{>` is an infix like any other:
//! `my $x = 1 { 2` applies it, and `say 1 { 2` applies it to the result of
//! `say 1` (#22962).

thread_local! {
    /// Whether the expression being parsed ends at a `{`.
    static ENDS_AT_BRACE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };

    /// Whether a control statement's header is being parsed, a call in it
    /// included: the `{` there opens the statement's block.
    static IN_HEADER: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };

    /// Whether a declared `{` infix was ever looked at on this thread. Only
    /// then can the goal change what a text parses to.
    static CONSULTED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };

    /// Whether the expression being parsed ends at a comma, whatever is in it:
    /// the initializer of a scalar and the value of `name => ...`.
    static ENDS_AT_COMMA: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };

    /// Whether [`ends_at_comma`] was ever asked on this thread.
    static COMMA_CONSULTED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Whether the expression being parsed ends at a comma, so that a declared
/// prefix looser than the comma has one item as its operand.
// Cost: O(1).
pub fn ends_at_comma() -> bool {
    COMMA_CONSULTED.with(|c| c.set(true));
    ENDS_AT_COMMA.with(std::cell::Cell::get)
}

/// Run `parse` over an expression that ends at a comma (`ends`) or, in
/// brackets, does not.
// Cost: O(1) besides `parse`.
pub fn with_comma_goal<T>(ends: bool, parse: impl FnOnce() -> T) -> T {
    struct Restore(bool);
    impl Drop for Restore {
        fn drop(&mut self) {
            ENDS_AT_COMMA.with(|g| g.set(self.0));
        }
    }
    let _restore = Restore(ENDS_AT_COMMA.with(|g| g.replace(ends)));
    parse()
}

/// Whether `op`, a declared infix symbol, ends the expression being parsed
/// instead of continuing it.
// Cost: O(1).
pub fn stops_expression(op: &str) -> bool {
    if !op.starts_with('{') {
        return false;
    }
    CONSULTED.with(|c| c.set(true));
    ENDS_AT_BRACE.with(std::cell::Cell::get)
}

/// Whether a `{` opens the block of the control statement whose header is being
/// parsed, so that a name before it cannot take the block. The arguments of a
/// call do not claim it (`say foo { 2 }`). Read only for a name directly
/// followed by a block.
// Cost: O(1).
pub fn block_is_the_statements() -> bool {
    CONSULTED.with(|c| c.set(true));
    IN_HEADER.with(std::cell::Cell::get)
}

/// What keeps a memoized parse apart from one of the same text under another
/// goal (`parser::memo`): the `{` and the comma. An entry made before a goal
/// was consulted holds with and without it.
// Cost: O(1).
pub fn splits_memo() -> u8 {
    let mut goals = 0;
    if CONSULTED.with(std::cell::Cell::get) {
        goals |= u8::from(ENDS_AT_BRACE.with(std::cell::Cell::get))
            | u8::from(IN_HEADER.with(std::cell::Cell::get)) << 1;
    }
    if COMMA_CONSULTED.with(std::cell::Cell::get) {
        goals |= u8::from(ENDS_AT_COMMA.with(std::cell::Cell::get)) << 2;
    }
    goals
}

/// Whether `rest`, what follows a call's arguments, begins with a declared
/// `{` infix, which then takes the whole call as its left operand.
// Cost: O(i), i = declared infix operators in scope; O(1) unless `rest` is at
// a `{`.
pub fn infix_follows(rest: &str) -> bool {
    rest.starts_with('{')
        && as_statement(|| {
            crate::parser::stmt::simple::match_user_declared_infix_symbol_op(rest).is_some()
        })
}

/// Run `parse` with the goals set to `ends` and `header`, and restore the
/// enclosing ones.
// Cost: O(1) besides `parse`.
fn with_goal<T>(ends: bool, header: bool, parse: impl FnOnce() -> T) -> T {
    struct Restore(bool, bool);
    impl Drop for Restore {
        fn drop(&mut self) {
            ENDS_AT_BRACE.with(|g| g.set(self.0));
            IN_HEADER.with(|g| g.set(self.1));
        }
    }
    let _restore = Restore(
        ENDS_AT_BRACE.with(|g| g.replace(ends)),
        IN_HEADER.with(|g| g.replace(header)),
    );
    with_comma_goal(false, parse)
}

/// Run `parse` as a call's arguments, which end at a `{`.
// Cost: O(1) besides `parse`.
pub fn ending_at_brace<T>(parse: impl FnOnce() -> T) -> T {
    with_goal(true, IN_HEADER.with(std::cell::Cell::get), parse)
}

/// Run `parse` as a call's arguments in parentheses, where no `{` belongs to a
/// statement around the call.
// Cost: O(1) besides `parse`.
pub fn in_parens<T>(parse: impl FnOnce() -> T) -> T {
    with_goal(true, false, parse)
}

/// Run `parse` as a control statement's header, whose block follows it.
// Cost: O(1) besides `parse`.
pub fn as_header<T>(parse: impl FnOnce() -> T) -> T {
    with_goal(true, true, parse)
}

/// Run `parse` as a statement, which has no goal of its own.
// Cost: O(1) besides `parse`.
pub fn as_statement<T>(parse: impl FnOnce() -> T) -> T {
    with_goal(false, false, parse)
}
