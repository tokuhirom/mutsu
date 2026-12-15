use Test;

# `callwith`/`callsame`/`nextsame` called as functions go straight to the
# re-dispatcher when no user routine carries the name (#15688), and a
# user-declared `sub callwith` or a lexical `&callsame` still shadows it.
# Expected values are the `raku` (v2026.11) output.

plan 10;

class P is Proxy {
    has $.a;
    method new(:$FETCH, :$STORE, *%h) is raw { callwith(:$FETCH, :$STORE) }
}
my $stored = 0;
my $p;
$p := P.new(FETCH => -> $ { 42 }, STORE => -> $, $v { $stored = $v }) for ^3;
is $p, 42, 'a Proxy subclass built through callwith FETCHes';
$p = 7;
is $stored, 7, '... and STOREs';

class A { method m($x) { "A:$x" } }
class B is A { method m($x) { "B>" ~ callwith($x + 1) } }
my @b = B.new.m(1) xx 3;
is @b[2], 'B>A:2', 'callwith in a method, called repeatedly';

class C is A { method m($x) { "C>" ~ nextsame } }
is C.new.m(5), 'A:5', 'nextsame does not return to the caller';

class D is A { method m($x) { "D>" ~ callsame() } }
is D.new.m(3), 'D>A:3', 'callsame()';

multi f(Int $x) { "int>" ~ callwith($x.Str) }
multi f(Cool $x) { "cool:$x" }
is f(9), 'int>cool:9', 'callwith in a multi sub';

{
    my &callwith := -> |c { "lexical callwith" };
    is callwith(1), 'lexical callwith', 'a lexical &callwith in the same frame shadows it';
}

{
    sub callwith(|c) { "user callwith" }
    class E is A { method m($x) { callwith($x) } }
    is E.new.m(1), 'user callwith', 'a declared sub callwith shadows the re-dispatcher';
}

{
    my &callsame = -> { "lexical callsame" };
    class F is A { method m($x) { callsame() } }
    todo 'a block lexical is not seen from the class method (#22307)';
    is F.new.m(2), 'lexical callsame', 'a lexical &callsame shadows the re-dispatcher';
}

is D.new.m(4), 'D>A:4', 'the re-dispatcher still answers outside those scopes';
