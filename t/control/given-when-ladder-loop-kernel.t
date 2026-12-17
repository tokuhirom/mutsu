use Test;

# A flattened `given` ladder over an Int topic inside a hot counted loop runs
# in the native loop kernel (ADR-22515 D3). Each case must give what the
# interpreter gives (MUTSU_KERNEL=off, MUTSU_GIVEN_FLATTEN=off).

plan 7;

{
    my $n = 0;
    for ^3000 -> $i {
        given $i % 3 {
            when 0 { $n = $n + 1 }
            when 1 { $n = $n + 2 }
            default { $n = $n + 3 }
        }
    }
    is $n, 6000, 'a three-way ladder in statement position';
}

{
    my $n = 0;
    for ^3000 -> $i {
        $n = $n + do given $i % 4 { when 0 { 10 }; when 3 { 1 }; default { 0 } };
    }
    is $n, 8250, 'the ladder value feeds an expression';
}

{
    my $n = 0;
    for ^3000 -> $i {
        given $i { when 2999 { $n = -1 }; default { $n = $n + $_ } }
    }
    is $n, -1, 'a clause reads the topic, the last one matches';
}

{
    my $n = 0;
    for ^3000 -> $i {
        given $i % 5 { when 0 { given $i % 2 { when 0 { $n = $n + 1 }; default { $n = $n + 100 } } }; default { } }
    }
    is $n, 30300, 'a nested ladder';
}

{
    my $n = 9223372036854775000;
    for ^3000 -> $i {
        given $i % 2 { when 0 { $n = $n + 1 }; default { $n = $n + 0 } }
    }
    is $n, 9223372036854776500, 'an overflow in a clause leaves the kernel and continues';
}

{
    my $n = 0;
    for ^3000 -> $i {
        given $i % 3 { when 1.0 { $n = $n + 1 }; default { } }
    }
    is $n, 1000, 'a Num literal matcher on an Int topic';
}

{
    my $s = 0e0;
    for ^3000 -> $i {
        given $i % 2 { when 0 { $s = $s + 0.5e0 }; default { $s = $s + 1e0 } }
    }
    is $s, 2250e0, 'Num clause bodies';
}
