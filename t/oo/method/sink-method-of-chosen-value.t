use v6;
use Test;

# #24771: a statement that chooses a value or passes one on sinks it, so the
# value's own `sink` method runs. A variable is not sunk.

plan 20;

my @log;
class Sunk { has $.name; method sink { @log.push: $!name } }
sub sunk($name) { Sunk.new(:$name) }
sub log-of(&code) { @log = (); code(); @log.join(',') }
my $yes = 1;
my $kept = sunk 'kept';

is log-of({ $yes && Sunk.new(:name<and>); Nil }), 'and', '&&';
is log-of({ $yes and Sunk.new(:name<and>); Nil }), 'and', 'and';
is log-of({ Sunk.new(:name<or>) or 5; Nil }), 'or', 'or';
is log-of({ Sunk.new(:name<dor>) // 5; Nil }), 'dor', '//';
is log-of({ try Sunk.new(:name<try>); Nil }), 'try', 'try with an expression';
is log-of({ try { Sunk.new(:name<try>) }; Nil }), 'try', 'try with a block';
is log-of({ do { Sunk.new(:name<do>) }; Nil }), 'do', 'do block';
is log-of({ await start { Sunk.new(:name<await>) }; Nil }), 'await', 'await';
{
    my &by-sub = sub { sunk 'code' };
    my &by-block = { Sunk.new(:name<block>) };
    is log-of({ by-sub(); Nil }), 'code', 'a sub in a code variable';
    is log-of({ by-block(); Nil }), 'block', 'a block in a code variable';
    my &variable = { $kept };
    is log-of({ variable(); Nil }), '', 'a block that answers a variable';
}
is log-of({ $yes ?? $kept !! 2; Nil }), '', 'a variable behind ?? !!';
is log-of({ $yes && $kept; Nil }), '', 'a variable behind &&';
is log-of({ $kept // 1; Nil }), '', 'a variable before //';
is log-of({ do { $kept }; Nil }), '', 'a variable in a do block';
is log-of({ my $r = $yes ?? sunk('wanted') !! 2; Nil }), '', 'a wanted value';

# rakudo does not sink a `?? !!` it cannot decide at compile time.
is log-of({ $yes ?? Sunk.new(:name<then>) !! 2; Nil }), '', '?? !!';
is log-of({ ($yes ?? (1, 2).map({ @log.push: $_ }) !! 2); Nil }), '1,2', '?? !! in parentheses runs a lazy Seq';
lives-ok { sub f { fail 'x' }; $yes ?? f() !! 2; 1 }, 'and does not throw a Failure without them';

is log-of({ Sunk.new(:name<but>) but 5; Nil }), 'but', 'an object with a mixed in value';
