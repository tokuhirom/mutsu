use v6;
use Test;

# The `CX::*` classes are declared like the other built-in exceptions, and a
# handler that runs after the signal unwound still gets every frame (#24279).

plan 8;

is CX::Warn.new(message => "q").raku, 'CX::Warn.new(message => "q")', '.raku shows the message';
is CX::Next.new.raku, 'CX::Next.new', '.raku without attributes';
is-deeply CX::Warn.^roles.map(*.^name).List, ('X::Control',), '.^roles';
is-deeply CX::Take.^mro.map(*.^name).List, <CX::Take Exception Any Mu>, '.^mro';

class Loud is CX::Warn { has $.z }
is Loud.new(message => "a", z => 3).message, 'a', 'a subclass takes the message';

sub frames(&code) {
    my @names;
    { CONTROL { default { @names = .backtrace.list.map(*.subname) } }; code() }
    @names[^3]
}
sub goes-on { proceed }
sub ends    { succeed 3 }
sub is-done { done }
is-deeply frames(&goes-on), ('THROW-NIL', 'proceed', 'goes-on'), 'frames of a proceed';
is-deeply frames(&ends), ('THROW', 'succeed', 'ends'), 'frames of a succeed';
is-deeply frames(&is-done), ('THROW-NIL', 'done', 'is-done'), 'frames of a done';
