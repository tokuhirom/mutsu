use Test;

# The error of a type object given to a `:D` parameter names the routine that
# refused it, not the one that called it.

plan 16;

sub refused(&code) {
    code();
    CATCH { default { return (.routine || "<anon>") ~ ' ' ~ .param } }
}

sub given(Int:D $x) { }
sub by-default($y = given(Int)) { }
sub calls-given { given(Int) }
sub calls-by-default { by-default() }
sub calls-inner { my sub inner(Int:D $x) { }; inner(Int) }
sub calls-in-a-loop { for 1 { sub looped(Int:D $x) { }; looped(Int) } }
sub calls-anonymous { my &code = sub (Int:D $x) { }; code(Int) }
sub calls-pointy { my &code = -> Int:D $x { }; code(Int) }
sub calls-itself(Int:D $x) { calls-itself(Int) }
class C {
    method takes(Int:D $x) { }
    method calls { self.takes(Int) }
    method calls-sub { given(Int) }
}

is refused({ given(Int) }), 'given $x', 'a sub';
is refused({ calls-given }), 'given $x', 'called in a sub';
is refused({ calls-by-default }), 'given $x', 'in the default of a parameter';
is refused({ calls-inner }), 'inner $x', 'a lexical sub';
is refused({ calls-in-a-loop }), 'looped $x', 'a sub of a loop';
is refused({ calls-anonymous }), '<anon> $x', 'an anonymous sub';
is refused({ calls-pointy }), '<anon> $x', 'a pointy block';
is refused({ calls-itself(1) }), 'calls-itself $x', 'a sub that calls itself';
is refused({ C.calls }), 'takes $x', 'a method';
is refused({ C.calls-sub }), 'given $x', 'a sub called in a method';
is refused({ sub f(Int:D $x) { }; f(Int) }), 'f $x', 'a sub declared in the block';

is refused({ sub f(Int:D $) { }; f(Int) }), 'f <anon>', 'a parameter without a name';
is refused({ sub f(Int:D \v) { }; f(Int) }), 'f v', 'a sigilless parameter';
is refused({ sub f(Int:D :$k) { }; f(k => Int) }), 'f $k', 'a named parameter';
is refused({ sub f(Int:U $u) { }; f(3) }), 'f $u', 'an instance given for a type object';
is refused({ class D { method m(D:D $s:) { } }; D.m }), 'm $s', 'a named invocant';
