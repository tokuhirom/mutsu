use v6;
use Test;

# A sub of a module, package or class body reads the body's variable, also when
# the block that calls it declares its own variable of the same name (#23667).

plan 24;

my @seen;

module Plain {
    my $q = 3;
    sub f { $q }
    { my $q = 5; @seen.push: f() }
    if 1 { my $q = 5; @seen.push: f() }
    for 5 { my $q = $_; @seen.push: f() }
    try { my $q = 5; @seen.push: f() }
}
is-deeply @seen, [3, 3, 3, 3], 'block, if, for and try in a module';

@seen = ();
module Pointy {
    my $q = 3;
    sub f { $q }
    for 5 -> $q { @seen.push: f() }
    given 5 -> $q { @seen.push: f() }
    with 5 -> $q { @seen.push: f() }
    if 5 -> $q { @seen.push: f() }
}
is-deeply @seen, [3, 3, 3, 3], 'the parameter of a pointy block';

@seen = ();
module DoBlock {
    my $q = 3;
    sub f { $q }
    @seen.push: (do { my $q = 5; f() });
    my $x = do { my $q = 5; f() };
    @seen.push: $x;
}
is-deeply @seen, [3, 3], 'a do block inside an expression';

@seen = ();
module Writes {
    my $q = 3;
    sub bump { $q++ }
    { my $q = 5; bump(); @seen.push: $q }
    @seen.push: $q;
    $q = 10;
    { my $q = 5; bump(); @seen.push: $q }
    @seen.push: $q;
    for 7 -> $q { bump() }
    @seen.push: $q;
}
is-deeply @seen, [5, 4, 5, 11, 12], 'a store in the sub reaches the body';

@seen = ();
module Aggregates {
    my @a = 1, 2;
    my %h = a => 1;
    sub fa { @a.elems }
    sub fh { %h<a> }
    { my @a = 1, 2, 3; my %h = a => 9; @seen.push: fa(); @seen.push: fh() }
    @seen.push: @a.elems;
}
is-deeply @seen, [2, 1, 2], 'arrays and hashes';

@seen = ();
module Later {
    my $q = 3;
    sub f { $q }
    { my $q = 5; f() }
    $q = 4;
    { my $q = 5; @seen.push: f() }
    @seen.push: $q;
}
is-deeply @seen, [4, 4], 'an assignment between two such blocks';

@seen = ();
class Klass {
    my $q = 3;
    sub f { $q }
    { my $q = 5; @seen.push: f() }
    for 5 -> $q { @seen.push: f() }
    method m { $q }
}
is-deeply @seen, [3, 3], 'a class body';
is Klass.m, 3, '... and its methods after it';

@seen = ();
package Pack {
    my $q = 3;
    sub f { $q }
    { my $q = 5; @seen.push: f() }
}
is-deeply @seen, [3], 'a package body';

@seen = ();
module Outer {
    my $q = 7;
    sub f { $q }
    module Inner {
        my $q = 3;
        sub f { $q }
        { my $q = 5; @seen.push: f() }
    }
    { my $q = 5; @seen.push: f() }
}
is-deeply @seen, [3, 7], 'a module in a module, both with the variable';

@seen = ();
module Handled {
    my $q = 3;
    sub f { $q }
    { my $q = 5; @seen.push: f(); CATCH { } }
    CATCH { default { } }
}
is-deeply @seen, [3], 'a body with a CATCH';

@seen = ();
my $file-level = 1;
module Enclosing {
    sub f { $file-level }
    { my $file-level = 5; @seen.push: f() }
}
is-deeply @seen, [1], 'a variable of the file around the module';

module Kept {
    my $q = 3;
    { my $q = 5 }
    our sub g { $q }
    our sub set($v) { $q = $v }
}
is Kept::g(), 3, 'the variable is still there after the body';
Kept::set(8);
is Kept::g(), 8, '... and takes a store';

# With a role applied in the unit, bodies run in two parts.
my $two-parts = q:to/CODE/;
    my @r;
    role R { }
    class D does R { }
    module M {
        my $q = 3;
        sub f { $q }
        sub bump { $q++ }
        { my $q = 5; @r.push: f() }
        for 5 -> $q { @r.push: f() }
        with 5 -> $q { @r.push: f() }
        my $x = do { my $q = 5; f() };
        @r.push: $x;
        { my $q = 5; bump(); @r.push: $q }
        @r.push: $q;
        our sub g { $q }
    }
    @r.push: M::g();
    @r
    CODE
is-deeply $two-parts.EVAL, [3, 3, 3, 3, 5, 4, 4], 'a body run in two parts';

is-deeply EVAL(q:to/CODE/), [3, 3], '... with a CATCH';
    my @r;
    role R2 { }
    class D2 does R2 { }
    module M2 {
        my $q = 3;
        sub f { $q }
        { my $q = 5; @r.push: f(); CATCH { } }
        for 5 -> $q { @r.push: f() }
        CATCH { default { } }
    }
    @r
    CODE

is-deeply EVAL(q:to/CODE/), [3, 3], '... with a nested `our`';
    role R3 { }
    class D3 does R3 { }
    module M3 { my $q = 3; { our $q = 5 }; our sub g { $q } }
    class C3 { my $q = 3; { our $q = 5 }; method m { $q } }
    [M3::g(), C3.m]
    CODE

# The block's own variable is untouched by all this.
@seen = ();
module Own {
    my $q = 3;
    sub f { $q }
    { my $q = 5; f(); $q++; @seen.push: $q }
    for 5 -> $q is copy { f(); $q++; @seen.push: $q }
    @seen.push: $q;
}
is-deeply @seen, [6, 6, 3], 'the variable of the block';

@seen = ();
module ReadOnly {
    my $q = 3;
    sub bump { $q++ }
    for 5 -> $q { bump(); try { $q = 9 }; @seen.push: $q }
    @seen.push: $q;
    $q = 6;
    @seen.push: $q;
}
is-deeply @seen, [5, 4, 6], 'a read-only parameter does not make the body\'s one read-only';

@seen = ();
module Recursive {
    my $n = 0;
    sub f($i) { $n++; if $i { my $n = 100; f($i - 1) } }
    { my $n = 50; f(3) }
    @seen.push: $n;
}
is-deeply @seen, [4], 'recursion through a block with the name';

@seen = ();
module Closure {
    my $q = 3;
    my &c = { $q };
    { my $q = 5; @seen.push: c() }
    $q = 4;
    { my $q = 5; @seen.push: c() }
}
is-deeply @seen, [3, 4], 'a closure of the body';

@seen = ();
module Typed {
    my Int $q = 3;
    sub set($v) { $q = $v }
    { my Str $q = 'a'; set(4); @seen.push: $q }
    @seen.push: $q;
    throws-like { set('b') }, X::TypeCheck::Assignment, 'the type of the body\'s variable holds';
}
is-deeply @seen, ['a', 4], 'a block variable of another type';

@seen = ();
grammar Gram {
    my $q = 3;
    sub f { $q }
    { my $q = 5; @seen.push: f() }
    token TOP { x }
}
is-deeply @seen, [3], 'a grammar body';
