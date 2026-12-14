use Test;

# `$v ~~ T` with a built-in scalar on the left and a bare type name on the
# right answers a repeat from the type memo before the smartmatch protocol
# runs (#17876). These pin the cases that must still reach the protocol: each
# runs in a loop, so an answer remembered from the first pass would show.

plan 8;

my @strs = <a b c>;

sub loop(&check) { (^3).map({ check(@strs[$_]) }).List }

is-deeply loop(-> $v { $v ~~ Positional }), (False, False, False), 'Str ~~ Positional';
is-deeply loop(-> $v { $v ~~ Cool }), (True, True, True), 'Str ~~ Cool';
is-deeply loop(-> $v { $v !~~ Positional }), (True, True, True), 'Str !~~ Positional';

# A class's type object with its own ACCEPTS answers through it every time.
class Picky {
    method ACCEPTS($x) { $x eq 'b' }
}
is-deeply loop(-> $v { $v ~~ Picky }), (False, True, False), 'user ACCEPTS on the type object';

# The memo may already hold the nominal answer from a parameter check.
sub takes(Picky $p?) { 1 }
try takes(@strs[0]);
is-deeply loop(-> $v { $v ~~ Picky }), (False, True, False),
    'user ACCEPTS after a nominal type check of the same value kind';

# A Proxy on the left is FETCHed each time.
my $count = 0;
my $p := Proxy.new(FETCH => method () { $count++; 'x' }, STORE => method ($) { });
my @r = (^3).map({ $p ~~ Positional });
is-deeply @r.List, (False, False, False), 'Proxy LHS matches its FETCHed value';
ok $count >= 3, 'the Proxy is FETCHed on every match';

# A type re-declared in an inner scope is the inner one there.
{
    my class Cool { }
    is-deeply loop(-> $v { $v ~~ Cool }), (False, False, False), 'a lexical class named Cool';
}
