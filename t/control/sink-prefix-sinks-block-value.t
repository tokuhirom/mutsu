use v6;
use Test;

# `sink { ... }` sinks what the block answers.

plan 6;

my @log;
class Seen { method sink { @log.push: 'sunk' } }

sink { (1, 2).map: { @log.push: $_ } }
is @log.join(','), '1,2', 'a lazy Seq runs';

@log = ();
sink { my $seq = (1, 2).map: { @log.push: $_ }; $seq }
is @log.join(','), '1,2', 'also one held in a variable';

@log = ();
sink { Seen.new }
is @log.join(','), 'sunk', 'the `sink` method of the value is called';

sub failing { fail 'no' }
throws-like { sink { failing() }; 1 }, X::AdHoc, message => 'no', 'a Failure throws';

is-deeply (sink { 4 }), Nil, 'the prefix answers Nil';
is (sub { sink { return 3 }; 4 })(), 3, 'a return in the block leaves the sub';
