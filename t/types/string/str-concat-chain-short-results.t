use Test;

# A `~` chain of short pieces (#22578): the inline intermediate takes the
# next piece where it stands, or becomes a buffer with room for it.
plan 8;
my ($a, $b, $c) = "Rex", 4, "Labrador";
is $a ~ " has " ~ $b ~ " legs", "Rex has 4 legs", 'short chain stays correct';
is $a ~ " has " ~ $b ~ " legs (" ~ $c ~ ")", "Rex has 4 legs (Labrador)", 'chain reaching the inline limit';
my $long = $a ~ " has " ~ $b ~ " legs and a very long tail past thirty bytes";
is $long.chars, 53, 'chain past the inline limit';
is "e" ~ "\x[301]" ~ "x", "\x[e9]x", 'a combining mark composes across the join';
is ("e" ~ "\x[301]").chars, 1, 'composed form is one char';
my $s = "ab"; my $t = $s ~ "cd"; $t ~= "ef"; is $s, "ab", 'the left operand is not changed';
is $t, "abcdef", 'append to a short result';
my @parts = (^20).map({ "x" ~ $_ ~ "," }); is @parts.join.chars, 70, 'many short chains';
