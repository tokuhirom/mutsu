use Test;

# A parameter's `where` is asked before its sub-signature takes the value
# apart, so a candidate that `where` refuses unpacks nothing.
plan 6;

my @seen;
multi p($v (:$a!, |) where { @seen.push('where'); .^name eq 'Nope' }) { "one" }
multi p($v) { "two" }
is p(5), 'two', 'a value the sub-signature cannot take is refused by `where`';
is @seen, ['where'], '`where` ran';

class Box { has $.n; method n { @seen.push('n'); $!n }; method big { $!n > 3 } }
@seen = ();
multi q(Box $b (:$n, |) where { @seen.push('where'); .big }) { "big $n" }
multi q(Box $b) { "small" }
is q(Box.new(:n(1))), 'small', 'refused before unpacking';
is @seen.join(' '), 'where', 'no accessor was called';

@seen = ();
sub r(:$b (:$n, |) where { @seen.push('where'); .big }) { "big $n" }
is r(b => Box.new(:n(5))), 'big 5', 'a named parameter unpacks after its `where`';
is @seen.head, 'where', 'in that order';
