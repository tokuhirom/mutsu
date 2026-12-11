use Test;

# A LAST phaser sees the last iteration's own body lexicals. One whose
# declaration has not run yet in that iteration is a fresh, uninitialized
# variable -- its type object, an empty Array/Hash -- not the previous
# iteration's value or `Any` (#20955), as in rakudo.

plan 9;

{
    my $got;
    for 1..3 -> $i {
        last;
        my Int $pos = 1;
        LAST { $got = $pos }
    }
    is $got.raku, "Int", 'a typed my declared after `last` reads its type object';
}

{
    my ($a, $b);
    for 1..3 -> $i {
        my Int $x = $i;
        last if $i == 2;
        my Str $y = "s$i";
        LAST { $a = $x; $b = $y }
    }
    is $a, 2, 'a variable declared before `last` has this iteration\'s value';
    is $b.raku, "Str", 'one declared after `last` is fresh, not the previous iteration\'s';
}

{
    my ($arr, $hash, $dflt);
    for 1..3 -> $i {
        last if $i == 2;
        my @a = $i, $i;
        my %h = a => $i;
        my $d is default(42) = $i;
        LAST { $arr = @a.raku; $hash = %h.raku; $dflt = $d }
    }
    is $arr, '[]', 'an Array declared after `last` is empty';
    is $hash, '{}', 'a Hash declared after `last` is empty';
    is $dflt, 42, 'a scalar declared after `last` holds its `is default`';
}

{
    my $got;
    for 1..3 -> $i {
        last if $i == 3;
        state $s = 0;
        $s++;
        LAST { $got = $s }
    }
    is $got, 2, 'a state variable keeps its value across iterations';
}

{
    my $got;
    for 1..3 -> $i { my $v = $i; LAST { $got = $v } }
    is $got, 3, 'a loop that runs out sees its last iteration\'s value';
}

{
    my $n = 0;
    my $got;
    while $n < 3 { $n++; last if $n == 2; my Int $w = $n; LAST { $got = $w } }
    is $got.raku, "Int", 'a while loop too';
}
