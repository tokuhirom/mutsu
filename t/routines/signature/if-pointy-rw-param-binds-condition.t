use Test;

# #20932: a pointy `if` whose signature needs the real binder (a trait, a
# type, a default, ...) handed it a COPY of the condition, so an `is rw`
# parameter wrote the copy and the condition's variable kept its value.
# The condition is bound now, as `with` already did.

plan 9;

{
    my $x = 3;
    if $x -> $t is rw { $t = 5 }
    is $x, 5, 'if: an is rw pointy parameter writes the condition variable';
}

{
    my $y = 3;
    with $y -> $t is rw { $t = 6 }
    is $y, 6, 'with: the same';
}

{
    my @a = 1, 2;
    if @a[1] -> $t is rw { $t = 9 }
    is-deeply @a, [1, 9], 'if: an array element condition is written through';
}

{
    my %h = a => 1;
    if %h<a> -> $t is rw { $t = 7 }
    is-deeply %h, {a => 7}, 'if: a hash element condition is written through';
}

{
    my $x = 3;
    if $x -> Int $t is rw { $t = 4 }
    is $x, 4, 'if: a typed is rw parameter writes the condition variable';
}

{
    my $x = 3;
    if $x -> $t is copy { $t = 0 }
    is $x, 3, 'if: an is copy parameter leaves the condition variable alone';
}

{
    my $x = 0;
    my $seen;
    if $x -> $t is rw { $t = 1 } else -> $e { $seen = $e }
    is "$x $seen", '0 0', 'else: receives the condition value; nothing written';
}

throws-like { if 5 -> $t is rw { $t = 1 } }, X::Parameter::RW,
    'if: a literal condition is not a writable container';

{
    my $x = 3;
    my $r = do if $x -> $t is rw { $t++; $t * 10 }
    is "$x $r", '4 40', 'if: the branch value and the write both happen';
}
