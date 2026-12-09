use Test;

# ADR-11276 §9.226: `COERCE` is a row of `Str`, the only built-in type Rakudo
# declares it on. A class inheriting `Str` reaches it through its MRO; a class
# inheriting `Int` (or another scalar type) has no `COERCE` method, though
# its call-syntax coercion `CI(4)` still builds one. Expectations are rakudo
# 2026.11's.

plan 13;

class CM is Str { }

isa-ok CM.COERCE('y'), CM, 'a Str subclass coerces through Str.COERCE';
is CM.COERCE('y'), 'y', '... carrying the string';
is CM.^lookup('COERCE').package.^name, 'Str', '.^lookup finds Str.COERCE';
is CM.^can('COERCE').elems, 1, '.^can sees it';
{
    my $m = 'COERCE';
    isa-ok CM."$m"('z'), CM, 'COERCE through a dynamic name';
}
is Str.COERCE('x'), 'x', 'Str.COERCE of a string';

class CI is Int { }
is CI.^can('COERCE').elems, 0, 'an Int subclass has no COERCE';
throws-like { CI.COERCE(5) }, X::Method::NotFound,
    'calling it is X::Method::NotFound';
isa-ok CI(4), CI, 'the call-syntax coercion still builds the subclass';
sub g(CI(Int) $a) { $a }
isa-ok g(3), CI, 'and so does a coercion type';

class Own is Int { method COERCE($v) { 'own' } }
is Own.COERCE(1), 'own', "a class's own COERCE wins";

class Custom is Str { method COERCE($v) { self.new } }
is Custom('anything').Str, '', "a Str subclass's own COERCE wins over Str's";

my CM() $x = 'w';
isa-ok $x, CM, 'a coercion-typed variable';
