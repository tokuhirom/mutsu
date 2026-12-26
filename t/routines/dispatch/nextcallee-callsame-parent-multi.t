use Test;

# A `nextcallee` continuation whose method defers again: the class's `multi`s
# behind it are chosen by the arguments, not taken in order (#24428).

plan 9;

class AST { }
class Driver {
    multi method p(Str $q) { "str $q" }
    multi method p(AST $q) { 'ast:' ~ self.p('x') }
}
role Pass { method p(|args) { callsame } }
role Next { method p(|c) { my &n = nextcallee; 'n(' ~ n(self, |c) ~ ')' } }

my $one = Driver.new but Next;
is $one.p('a'), 'n(str a)', 'a multi directly behind nextcallee (first candidate)';
is $one.p(AST.new), 'n(ast:n(str x))', 'a multi directly behind nextcallee (second candidate)';

my $two = (Driver.new but Pass) but Next;
is $two.p('a'), 'n(str a)', 'callsame behind nextcallee (first candidate)';
is $two.p(AST.new), 'n(ast:n(str x))', 'callsame behind nextcallee (second candidate)';

my $three = ((Driver.new but Pass) but Next) but Next;
is $three.p(AST.new), 'n(n(ast:n(n(str x))))', 'two nextcallees in front of the callsame';

class Mid is Driver { method p(|args) { callsame } }
class Low is Mid { method p(|c) { my &n = nextcallee; n(self, |c) } }
is Low.new.p('a'), 'str a', 'the same through class inheritance (first candidate)';
is Low.new.p(AST.new), 'ast:str x', 'the same through class inheritance (second candidate)';

is (Driver.new but Pass).p(AST.new), 'ast:str x', 'callsame without a nextcallee in front';
class Keep is Mid { method p(|c) { nextcallee } }
my &kept = Keep.new.p('a');
is kept(Mid.new, AST.new), 'ast:str x', 'a kept continuation called later with other arguments';
