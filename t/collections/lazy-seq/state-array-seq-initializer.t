use Test;

# A `state` array or hash initialized from a Seq that has not run yet takes
# its values, as `my @a = ...` does; the initializer still runs only once.
# Checked against rakudo.

plan 5;

sub grepped { state @p = (1, 2, 3).grep(* > 1); @p }
is-deeply grepped(), [2, 3], 'a grep Seq fills a state array';
is-deeply grepped(), [2, 3], 'and the state array keeps its values';

my @t = 1, 2, 3;
sub mapped { state @p = @t.map(* * 10); @p }
is-deeply mapped(), [10, 20, 30], 'a map Seq over an outer array';

my $runs = 0;
sub once { state @p = (1, 2).map({ $runs++; $_ }); @p }
once() for ^3;
is $runs, 2, 'the initializer runs on the first call only';

sub hashed { state %h = (1, 2).map({ $_ => $_ * 2 }); %h }
is hashed()<2>, 4, 'a Seq of pairs fills a state hash';
