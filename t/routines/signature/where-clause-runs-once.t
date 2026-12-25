use v6;
use Test;

# The dispatch runs each `where` clause of a call once: the constructor's
# native path and the binder both take its verdict.

plan 19;

my $ran = 0;
sub saw($x) { $ran++; $x }
sub runs(&call) { $ran = 0; my $answer = call(); ($ran, $answer) }

class Matrix {
    has $.via;
    has @.values;
    multi method new(:@values! where { saw(@values.all ~~ Numeric:D) }, :$scale = 1) {
        self.bless(via => 'values', :@values)
    }
    multi method new(:@rules! where { saw(@rules.all ~~ Pair:D) }) {
        self.bless(via => 'rules')
    }
}

my ($n, $m) = runs { Matrix.new(values => [1, 2, 3]) };
is $m.via, 'values', 'the first `new` candidate wins on its named argument';
is $n, 1, '... and its clause ran once';
($n, $m) = runs { Matrix.new(rules => [a => 1,]) };
is $m.via, 'rules', 'the second candidate wins on its own named argument';
is $n, 1, '... and only its clause ran, once';
($n, $m) = runs { Matrix.new(via => 'default') };
is $m.via, 'default', 'a call no candidate can take is the default constructor\'s';
is $n, 0, '... and runs no clause';
($n, $m) = runs { Matrix.new(values => ['a', 'b']) };
is $m.values.join(','), 'a,b', 'a refused `where` falls back to the default constructor';
nok $m.via.defined, '... which runs instead of the candidate';

class Picks {
    multi method pick(:$low!  where { saw($_ < 10) }) { "low $low" }
    multi method pick(:$high! where { saw($_ > 10) }) { "high $high" }
    multi method need(:$low! where { $_ < 10 }) { "low $low" }
    multi method need(:$high!) { "high $high" }
    multi method opt(Int $x, :$k where { saw(!$_.defined || $_ > 1) }) { "opt {$k // 'none'}" }
    multi method opt(Str $x) { 'str' }
}
is-deeply runs({ Picks.pick(low => 3) }), (1, 'low 3'), 'a named `where` of a method runs once';
is-deeply runs({ Picks.pick(high => 30) }), (1, 'high 30'), '... for either candidate';
is runs({ Picks.opt(1, k => 5) })[1], 'opt 5', 'an optional named parameter binds';
is runs({ Picks.opt(1) })[1], 'opt none', '... and its clause accepts the omitted one';
dies-ok { Picks.opt(1, k => 0) }, 'a clause that refuses its argument still refuses the call';
dies-ok { Picks.need(low => 30) }, '... for a required named parameter too';

multi sub f(:$a! where { saw($_ > 1) }) { "a $a" }
multi sub f(:$b! where { saw($_ > 1) }) { "b $b" }
is-deeply runs({ f(a => 2) }), (1, 'a 2'), 'a named `where` of a sub runs once';
is-deeply runs({ f(b => 2) }), (1, 'b 2'), '... for either candidate';

multi sub g(:$v! where /(\d+)/) { "$0" }
multi sub g(:$w!) { 'w' }
is g(v => 'ab42'), '42', 'a named regex clause still sets $/ for the body';

constant DIGITS = /(\d+)/;
multi sub h(:$v! where { $_ ~~ DIGITS }) { "$0" }
multi sub h(:$w!) { 'w' }
is h(v => 'ab42'), '42', '... and so does a smartmatch against a constant regex';
multi sub k(:$v! where { ($_ ~~ /(\d+)/) ~~ Match:D }) { "$0" }
multi sub k(:$w!) { 'w' }
is k(v => 'ab42'), '42', '... or a regex inside a type check';
