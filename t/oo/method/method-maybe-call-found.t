use Test;

# `$o.?name`: the call of `name` where the class has it, `Nil` where it does
# not. Each form runs several times, on receivers of several classes at one
# call site: a later call may take a shorter way than the first.
plan 34;

sub thrice(&code) { (^3).map({ code() }).List }

class P { has $.v = 1; has $.w is rw = 2; has $!hidden = 3;
          method m($x = 5, :$n = 0) { $x + $n }; method !priv { 1 };
          method dies-notfound { self.nope }; method nil { Nil }; method list { 1, 2 } }
class Q is P { method m($x) { "Q{callsame}" } }
class N { }
class Sub { submethod only-here { 'here' } }
class SubKid is Sub { }

my $p = P.new;
is-deeply thrice({ $p.?v }), (1, 1, 1), 'accessor';
is-deeply thrice({ $p.?m }), (5, 5, 5), 'method without arguments';
is-deeply thrice({ $p.?m(7, :n(1)) }), (8, 8, 8), 'method with arguments';
is-deeply thrice({ P.new.?v }), (1, 1, 1), 'on an expression';
is-deeply thrice({ $p.?nope }), (Nil, Nil, Nil).List, 'no such method';
is-deeply thrice({ $p.?nope(1, :a) }), (Nil, Nil, Nil).List, 'no such method, with arguments';
is-deeply thrice({ $p.?hidden }), (Nil, Nil, Nil).List, 'a private attribute';
is-deeply thrice({ $p.?priv }), (Nil, Nil, Nil).List, 'a private method';
is-deeply thrice({ $p.?nil }), (Nil, Nil, Nil).List, 'a method answering Nil';
is-deeply thrice({ [$p.?list] }), ([1, 2], [1, 2], [1, 2]), 'a method answering a list';

my @seen;
for ^2 { for P.new, Q.new, N.new, 'str', 4, P, N { @seen.push: .?m(3) // 'none' } }
is-deeply @seen.List, (3, 'Q3', 'none', 'none', 'none', 3, 'none', 3, 'Q3', 'none', 'none', 'none', 3, 'none'),
    'several classes at one call site';

# An error of the method itself is not a missing method.
for ^2 {
    throws-like { $p.?dies-notfound }, X::Method::NotFound, 'a missing method inside the method';
    dies-ok { $p.?m('x' => 1, 2, 3) }, 'arguments the method refuses';
    dies-ok { P.?v }, 'an accessor on a type object';
}

# Assigning through it, and arguments that are written to.
$p.?w = 9;
is $p.w, 9, 'assignment to an rw accessor';
class RW { method inc($x is rw) { $x++ } }
my $n = 1;
RW.new.?inc($n) for ^3;
is $n, 4, 'an is rw parameter';

is Sub.new.?only-here, 'here', 'a submethod of the class';
is-deeply thrice({ SubKid.new.?only-here }), (Nil, Nil, Nil).List, 'a submethod is not inherited';

# Multi methods, roles, mixins, handles, FALLBACK.
class Mu1 { multi method m(Int $x) { "int $x" }; multi method m(Str $x) { "str $x" } }
is-deeply thrice({ (Mu1.new.?m(1), Mu1.new.?m('a')) }), (('int 1', 'str a') xx 3).List, 'multi method';
throws-like { Mu1.new.?m(1.5) }, X::Multi::NoMatch, 'no candidate matches';
role R { has $.r = 'r'; method rm { 'rm' } }
class WithR does R { }
is-deeply thrice({ (WithR.new.?r, WithR.new.?rm) }), (('r', 'rm') xx 3).List, 'from a role';
my $mixed = N.new but R;
is-deeply thrice({ ($mixed.?r, $mixed.?rm, N.new.?rm) }), (('r', 'rm', Nil) xx 3).List, 'from a mixin';
class H { has $.p handles <v> = P.new }
is-deeply thrice({ H.new.?v }), (1, 1, 1), 'handles';
class F { method FALLBACK($name, |c) { "fb $name" } }
is-deeply thrice({ F.new.?zip-zap }), ('fb zip-zap' xx 3).List, 'FALLBACK';

# A method added later, and a wrapped one.
class Late { }
is-deeply thrice({ Late.new.?now-here }), (Nil, Nil, Nil).List, 'before the method exists';
Late.^add_method('now-here', method () { 'added' });
is-deeply thrice({ Late.new.?now-here }), ('added' xx 3).List, 'after it was added';
class W { method m { 'plain' } }
sub ask($o) { $o.?m }
W.^find_method('m').wrap(method () { 'wrapped ' ~ callsame });
is-deeply thrice({ ask(W.new) }), ('wrapped plain' xx 3).List, 'after a wrap';

# The method's own `X::Method::NotFound` is no miss, however often the same place calls it.
class Own { method m { die X::Method::NotFound.new(:method<m>, :typename<Own>, :invocant(self)) } }
my @raised;
for ^12 { my $r = (try Own.new.?m); @raised.push($!.^name); $! = Nil }
is-deeply @raised.unique.List, ('X::Method::NotFound',), 'the exception of the method itself';
sub own-again() { my @in; for ^12 { my $o = Own.new; try $o.?m; @in.push($!.^name); $! = Nil }; @in }
is-deeply own-again().unique.List, ('X::Method::NotFound',), '... on a variable in a sub';

# The other modifiers ask every class.
is-deeply Q.new.+m(3), ('Q3', 3), '.+';
is-deeply (N.new.*m(3)).List, (), '.*';
