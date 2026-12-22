use Test;

# An argument-less `.join` / `.sum` on a `Seq` consumes it once, like every
# other consumer (#22833).

plan 11;

my @a = 1, 2, 3;
is @a.map(* * 2).join, '246', 'join of a map Seq';
is @a.map(* * 2).sum, 12, 'sum of a map Seq';
is (1..4).map({ $_ + 1 }).sum, 14, 'sum of a Range map';
is @a.grep(* > 1).join, '23', 'join of a grep Seq';
is ().map({ $_ }).join, '', 'join of an empty Seq';
is ().map({ $_ }).sum, 0, 'sum of an empty Seq';
is <a b>.Seq.join, 'ab', 'join of a settled Seq';

my $s = @a.map(* + 1);
is $s.join, '234', 'first join consumes the Seq';
throws-like { $s.join }, X::Seq::Consumed, 'a second join reports the consumed Seq';

my $t = @a.map(* + 1);
is $t.sum, 9, 'first sum consumes the Seq';
throws-like { $t.sum }, X::Seq::Consumed, 'a second sum reports the consumed Seq';

