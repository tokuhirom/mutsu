use Test;

# Code in an `EVAL` is not in the scope of the dispatcher around it: a
# redispatch keyword there dies instead of reaching the enclosing routine's
# next candidate (#23054). A dispatcher the EVAL'd code starts itself works.

plan 16;

my constant $NO = /'is not in the dynamic scope of a dispatcher'/;

for <callsame nextsame callwith(2) nextcallee lastcall> -> $code {
    my multi sub q(Int:D $k) { try EVAL $code; ~$! }
    my multi sub q(Any $k) { 'next' }
    like q(1), $NO, "$code in a multi candidate";
}

class A { method m { 'A' } }
class B is A { method m { try EVAL 'callsame'; ~$! } }
like B.new.m, $NO, 'in a method';

class S { method Str { try EVAL 'callsame'; ~$! } }
like S.new.Str, $NO, 'in a method that overrides a core one';

sub wrapped($x) { "original $x" }
&wrapped.wrap(-> $x { try EVAL 'callsame'; ~$! });
like wrapped(1), $NO, 'in a wrapper';

multi sub inner-sub(Int:D $k) { try EVAL 'sub g { callsame }; g()'; ~$! }
multi sub inner-sub(Any $k) { 'next' }
like inner-sub(1), $NO, 'in a sub the EVAL declares';

sub helper { callsame }
multi sub outer-sub(Int:D $k) { try EVAL 'helper()'; ~$! }
multi sub outer-sub(Any $k) { 'next' }
like outer-sub(1), $NO, 'in an outer sub the EVAL calls';

multi sub again(Int:D $k) { EVAL 'samewith("a")' }
multi sub again(Any $k) { "any $k" }
is again(1), 'any a', 'samewith still re-calls the enclosing routine';

multi sub own(Int:D $k) { EVAL 'multi g(Int $x) { callsame }; multi g($x) { "own" }; g(1)' }
multi sub own(Any $k) { 'next' }
is own(1), 'own', 'a multi the EVAL declares has its own dispatcher';

multi sub own-class(Int:D $k) {
    EVAL 'class P { method m { "P" } }; class Q is P { method m { callsame() ~ "Q" } }; Q.new.m'
}
multi sub own-class(Any $k) { 'next' }
is own-class(1), 'PQ', 'so does a class';

multi sub own-new(Int:D $k) { EVAL 'class N { method new { callsame } }; N.new.^name' }
multi sub own-new(Any $k) { 'next' }
is own-new(1), 'N', 'also when the next candidate is a core method';

multi sub after(Int:D $k) { try EVAL 'die 1'; my $r = callsame; "after $r" }
multi sub after(Any $k) { 'next' }
is after(1), 'after next', 'the dispatcher is back after the EVAL';

multi sub returned(Int:D $k) { my &c = EVAL 'sub { callsame }'; "got {c()}" }
multi sub returned(Any $k) { 'next' }
is returned(1), 'got next', 'a sub the EVAL returned reaches it when called outside';
