use v6;
use Test;

# An `nqp::` op mutsu does not implement used to fall through the
# package-prefix strip in `call_function_fallback` and reach Raku's same-named
# builtin — with *different* semantics. `nqp::index("hello", "z")` returned
# Raku's Nil where nqp yields -1, and nqp code branches on exactly that
# (`!= -1`). A silent wrong answer is worse than an error, so an unimplemented
# nqp op now fails loudly and names itself.
#
# The `nqp::` namespace is reserved and its op set documented, so rejecting an
# unimplemented one is safe.

plan 7;

# The ops mutsu really does implement keep working (they are matched under
# their full `nqp::` name, before this guard).
{
    use nqp;
    is nqp::ordat("abc", 1), 98, 'an implemented nqp op still works';
}

# (`nqp::index` was the example here until the String::Utils slice implemented
# it -- like the two below, the example must stay an op mutsu does NOT provide.
# `nqp::reverse` keeps the point intact: Raku's `reverse("abc")` is the
# one-element list `("abc")`, nqp's is the string `"cba"`.)
throws-like 'use nqp; nqp::reverse("abc")', X::AdHoc,
    message => /'Unsupported nqp:: op' .* 'nqp::reverse'/,
    'an unimplemented nqp op fails instead of aliasing to the Raku builtin';

# (`nqp::chars` was the example here until the CBOR::Simple slice implemented
# it, then `nqp::objectid` until the object-op slice (#11499) did, then
# `nqp::setwho` until the last object-op slice did, then `nqp::forceouterctx`
# until ADR-11504's slice (#11504) did, then `nqp::p6capturelexwhere` until
# the last p6* slice (#11505) did. `nqp::mvmstartprofile` is recorded as not
# applicable (ADR-11504 §2.2), so it stays an op mutsu does NOT provide.)
throws-like 'use nqp; nqp::mvmstartprofile($_)', X::AdHoc,
    message => /'nqp::mvmstartprofile'/,
    'and names the op it could not provide';

# (`nqp::substr` was the example here until the String::Utils slice implemented
# it, then `nqp::chr` until the JSON::Fast slice did, then `nqp::sprintf` until
# the string-op slice (#11495) did, then `nqp::cas` until the atomic-op slice
# (#11502) did, then `nqp::signal`, `nqp::watchfile`, `nqp::spawnprocasync`
# and `nqp::asyncconnect` until the async slices (#11502) did, then
# `nqp::nativecallinvoke` until the NativeCall slice (#11504) did. This
# example must remain a real nqp op that mutsu does not provide;
# `nqp::mvmendprofile` is recorded as not applicable (ADR-11504 §2.2), so it
# stays unsupported for good.)
throws-like 'use nqp; nqp::mvmendprofile()', X::AdHoc,
    message => /'nqp::mvmendprofile'/,
    'including an unsupported profiling op';

# Regression guard: this must stay scoped to `nqp::`. An ordinary qualified
# call still resolves through the package-prefix strip.
{
    module M { our sub f() { 42 } }
    is M::f(), 42, 'a qualified user sub still resolves';
}

# A non-`nqp` qualified call whose short name resolves to nothing fails too now
# — it used to reach Raku's `index` and return 2
# (news/2026-07/qualified-call-no-longer-aliases-a-builtin.md) — but it reports
# raku's own error, not this file's nqp-specific one, so the guard above stays
# scoped to `nqp::`.
throws-like 'Foo::Bar::index("hello", "l")', X::AdHoc,
    message => /"Could not find symbol '&index' in 'GLOBAL::Foo::Bar'"/,
    'a non-nqp qualified call reports raku\'s error, not the nqp one';

# `use nqp` itself stays a no-op pragma.
{
    lives-ok { EVAL 'use nqp; 1' }, '`use nqp` still loads';
}
