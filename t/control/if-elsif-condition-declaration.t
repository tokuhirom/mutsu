use Test;

# A variable declared in the condition of an `elsif` belongs to the scope
# around the `if`, as one of the first condition does.

plan 11;

if 0 { } elsif my $a = 3 { is $a, 3, 'visible in its block' }
is $a, 3, '... and after the statement';

if 0 { } elsif my $b = 0 { } elsif my $c = 0 { } else { is "$b$c", '00', 'visible in the else' }
is "$b$c", '00', 'each elsif declares its own';

if 1 { } elsif my $d = 3 { }
is $d.raku, 'Any', 'a condition that never ran leaves the variable empty';

if 0 { } elsif (my Int $e = 2) == 2 { }
is $e, 2, 'inside a larger condition';
throws-like { $e = 'x' }, X::TypeCheck::Assignment, '... with its type';

if 0 { } elsif my @f = 1, 2 { }
is-deeply @f, [1, 2], 'an array';

my $g = 1;
if 0 { } else { if my $g = 3 { } }
is $g, 1, 'an if in an else block has a scope of its own';

my @seen;
for 1, 2 -> $n {
    if $n == 1 { } elsif my $h = $n { @seen.push: $h }
    @seen.push: $h // 'none';
}
is @seen, 'none 2 2', 'a loop makes a fresh one each time';

sub f($x) { if $x == 1 { 'one' } elsif my $y = $x * 2 { $y } }
is f(1) ~ f(4), 'one8', 'as the value of a sub';
