use Test;

# A sigilless parameter named `self` (`sub (\self) { ... }`) is the term
# `self` of the routine's body, in an anonymous sub too (#20540).

plan 6;

sub f(\self) { self }
is f(5), 5, 'a named sub';

my &g = sub (\self) { self + 1 };
is g(5), 6, 'an anonymous sub';

class P {
    has $.name = 'parser';
    has &!check;
    method run() {
        &!check = sub (\self) { self.name } unless &!check.defined;
        (&!check(self), &!check(P.new(name => 'other')))
    }
    method nested() { my &h = sub (\self) { self }; h(7) }
}
is-deeply P.new.run, ('parser', 'other'), 'inside a method, the parameter, not the invocant';
is P.nested, 7, 'an anonymous sub in a method body';

my &q = -> $self { $self * 2 };
is q(4), 8, 'a $self parameter is still its own lexical';
class E { method m($self: $x) { $self.^name ~ $x } }
is E.m(1), 'E1', 'an explicit $self invocant';
