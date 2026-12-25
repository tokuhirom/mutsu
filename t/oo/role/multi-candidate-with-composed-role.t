use v6;
use Test;
use NativeCall;

# A trait on one candidate of a multi is that candidate's own: the name still
# dispatches over all of them (#23839).

plan 18;

role R { method CALL-ME(|c) { "callme " ~ c.raku } }
multi sub trait_mod:<is>(Routine $r, :$zap!) { $r does R }

{
    multi sub f(Str $s) is zap { "str" }
    multi sub f(Int $n) { "int $n" }
    is f('a'), 'callme \("a")', 'the marked candidate runs its CALL-ME';
    is f(4), 'int 4', 'the other candidate is its own';
    is &f(4), 'int 4', '&f(...) dispatches';
    my &h = &f;
    is h(4), 'int 4', 'so does a copy of &f';
    is h('a'), 'callme \("a")', '... to the marked candidate too';
    is (4, 'a').map(&f).join('|'), 'int 4|callme \("a")', '&f as a callback';
    is 4.&f, 'int 4', '.&f';
    is f(|(4,)), 'int 4', 'a slipped argument';
    is EVAL('f(4)'), 'int 4', 'from EVAL';
    is (f($_) for 1, 'b', 2).join('|'), 'int 1|callme \("b")|int 2', 'one call site, both candidates';
    is &f.^name, 'Sub', '&f is not the marked candidate';
}

{
    multi sub g(Int $n) { "int $n" }
    multi sub g(Str $s) is zap { "str" }
    is g('a') ~ g(4), 'callme \("a")int 4', 'the marked candidate declared last';
}

{
    proto sub p(|) {*}
    multi sub p(Str $s) is zap { "str" }
    multi sub p(Int $n) { "int $n" }
    is p('a') ~ p(4), 'callme \("a")int 4', 'under a written proto';
}

{
    sub only(Str $s) is zap { "str" }
    is only('a'), 'callme \("a")', 'an only sub';
}

{
    multi sub nlen(Str --> size_t) is native is symbol('strlen') { * }
    multi sub nlen(Int $n) { "int $n" }
    is nlen('four'), 4, 'a native candidate';
    is nlen(4), 'int 4', 'beside a Raku one';
}

{
    multi sub slen(Int $n) { "int $n" }
    multi sub slen(Str --> size_t) is native is symbol('strlen') { * }
    is slen('four'), 4, 'a native candidate declared last';
    is slen(4), 'int 4', 'beside a Raku one';
}
