use Test;

# `with my $y = ...` topicalizes the declared variable itself, as
# `given my $y = ...` does (#20093). Every answer is rakudo's; checked
# against it.

plan 9;

with my $y = 3 { $_ = 5 }
is $y, 5, 'assigning the topic writes the declared variable';

with (my $z = 3) { $_ = 5 }
is $z, 5, 'a parenthesized declaration too';

with my $a = 1 { $_++ }
is $a, 2, 'an increment of the topic';

with my $b = "x" { .=uc }
is $b, 'X', 'a mutating method call on the topic';

my $seen;
with my $c = 2 -> $v { $seen = $v }
is $seen, 2, 'a pointy parameter gets the value';

my $n = 0;
my $topic;
with my $d = ++$n { $topic = "$_ $n" }
is $topic, '1 1', 'the condition runs once';
is $n, 1, '... and only once';

with my Int $f = 7 { $_ = 8 }
is $f, 8, 'a typed declaration';

my $ran = 'else';
with my $u = Any { $ran = 'with' }
is $ran, 'else', 'an undefined declaration takes no branch';
