use Test;

# A `::T` type capture on a named parameter binds before a later named
# parameter's `T` is checked in multi dispatch, as a positional one does
# (#21757, Proxy::Watched's `watch-var(::T :$type!, T :$init = $type)`).

plan 7;

proto sub wv(|) {*}
multi sub wv(::T :$type!, T :$init = $type) { "typed {$type.^name} {$init.raku}" }
multi sub wv(:$init!) { "init" }

is wv(:type(Int), :init(Int)), 'typed Int Int', 'both named arguments given';
is wv(:type(Int)), 'typed Int Int', 'the captured default';
is wv(:type(Int), :init(5)), 'typed Int 5', 'an instance of the captured type';
is wv(:init(5)), 'init', 'the other candidate still wins without :type';

multi sub v(::T :$a!, T :$b!) { "ok" }
multi sub v(:$z) { "z" }
throws-like { v(:a(1), :b("x")) }, X::Multi::NoMatch,
    'a named argument of another type does not match';
throws-like { v(:a(1), :b("x")) }, X::Multi::NoMatch,
    message => /'(::T  :$a!, T :$b!)'/,
    'the candidate list shows the capture';

multi sub w(::T Int $a, T $b) { "ok" }
multi sub w($x) { "x" }
throws-like { w(1, "a") }, X::Multi::NoMatch,
    message => /'(::T Int $a, T $b)'/,
    'a capture with a type shows both';
