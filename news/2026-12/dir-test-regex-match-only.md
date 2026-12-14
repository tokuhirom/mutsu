# `dir(:test($regex))` only asks whether each entry matches

A `dir` test that is a regex running no user code (no code block, subrule or
interpolation) is now matched without building a closure scope, a topic,
capture variables or a Match object per directory entry. The test is decided
once per listing.

This also fixes a leak: the test's match used to overwrite the caller's `$/`
and `$0`. rakudo binds that match's `$/` in `dir`'s own frame, so the caller's
last match survives; mutsu now agrees.

Readline's `LIBREADLINE` lists `/lib/x86_64-linux-gnu` (about 1,400 entries)
once per `is native(LIBREADLINE)` trait, so warm `use Readline` spends most of
its time here (#18003).
