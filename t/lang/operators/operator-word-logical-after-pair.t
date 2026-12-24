use Test;

# The loose word-logicals are looser than `=>` (#23521).
plan 13;

is-deeply (1 => 2 and 3), 3, 'and after a pair takes the whole pair';
is-deeply (a => 2 and 3), 3, 'also with a quoted key';
is-deeply (1 => 0 and 5), 5, 'a pair with a false value is true';
is-deeply (1 => 2 andthen 3), 3, 'andthen';
is-deeply (1 => 2 or 3), (1 => 2), 'or answers the pair';
is-deeply (0 or 1 => 2), (1 => 2), 'a pair as the right operand of or';
is-deeply (0 or 1 => 2 and 3), 3, 'and is tighter than or around a pair';
is-deeply (1 => 2 and 3 => 4), (3 => 4), 'pairs on both sides';
is-deeply (1 => 2 && 4), (1 => 4), '&& is tighter than a pair';

my $x;
($x = 1 => 2 and 3);
is-deeply $x, (1 => 2), 'an assignment ends before and';
$x = "k" => 2 and 3;
is-deeply $x, ("k" => 2), 'as a statement too';
my $y = 1 => 2 and 3;
is-deeply $y, (1 => 2), 'and in a declaration';
my %h = a => 1, b => 2 and 3;
is-deeply %h, { a => 1, b => 2 }, 'and in a hash declaration';
