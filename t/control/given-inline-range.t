use Test;

# ADR-19875: a slot-backed, when-free given runs in its caller's bytecode
# range. An exceptional exit restores the enclosing topic before execution
# resumes at the catcher or loop boundary.
plan 13;

is do given 3 { $_ + 4 }, 7, 'value-position given leaves its body value';
is (gather { given 4 { take $_; take $_ + 1 } }).join(','), '4,5',
    'a gather resumes inside an inline given after take';
is await(start { given 4 { await start { 1 }; $_ + 1 } }), 5,
    'a start task resumes inside an inline given after await';
is await(start { given 4 { await start { 1 }; given 2 { $_ + 3 } } }), 5,
    'a resumed task can enter another inline given';
sub with-value($x) { with $x { $_ + 2 } else { 0 } }
is with-value(4), 6, 'with body leaves its value';

{
    my @seen;
    given 1 {
        @seen.push($_);
        given 2 { @seen.push($_) }
        @seen.push($_);
    }
    is @seen.join, '121', 'nested inline given restores the outer topic';
}

{
    my $x = 4;
    sub bump($v is rw) { $v++ }
    given $x { bump($_) }
    is $x, 5, 'slot topic still aliases a writable scalar';
}

{
    sub early($x) { given $x { return $_ + 1 } }
    is early(5), 6, 'return unwinds an inline given';
    is do given 8 { $_ + 1 }, 9, 'a later inline given has fresh scope state';
}

{
    my @seen;
    for 1..3 {
        given $_ {
            next if $_ == 2;
            @seen.push($_);
        }
        @seen.push($_ * 10);
    }
    is @seen.join(','), '1,10,3,30', 'next unwinds the inline given before the next iteration';
}

{
    my @seen;
    for 1..3 {
        given $_ {
            last if $_ == 2;
            @seen.push($_);
        }
        @seen.push($_ * 10);
    }
    is @seen.join(','), '1,10', 'last unwinds the inline given before loop exit';
}

{
    $_ = 'outer';
    try { given 7 { die 'inside' } }
    is $_, 'outer', 'die unwinds the inline given before try resumes';
    is do given 9 { $_ + 1 }, 10, 'the next given is unaffected by the caught die';
}
