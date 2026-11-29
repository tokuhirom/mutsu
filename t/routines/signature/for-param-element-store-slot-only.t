use Test;

# A `for ... -> $i` body that stores into an array element (`@a[$i] = $v`)
# still cannot observe how `$i` is bound, so the loop binds it in its slot
# only (#19406). Everything the binding could show must answer as before.

plan 9;

{
    my @s = 0 xx 4;
    for ^10 -> $i { @s[$i +& 3] = $i * 2 }
    is @s.join(','), '16,18,12,14', 'stores indexed by the parameter';
}

{
    my $i = 'outer';
    my @s;
    for ^3 -> $i { @s[$i] = $i + 1 }
    is $i, 'outer', 'a same-named outer variable is untouched';
    is @s.join(','), '1,2,3', 'and the stores landed';
}

dies-ok { my @s; for ^3 -> $i { @s[$i] = 1; $i = 5 } }, 'the parameter is still readonly';

{
    my @a = 1, 2, 3;
    my @seen;
    for @a -> $x { @a[2] = 30 if $x == 1; @seen.push($x) }
    is @seen.join(','), '1,2,30', 'a store into the source array is seen by a later iteration';
}

{
    my @a = 1, 2, 3;
    my @seen;
    for @a -> $x { @a[0] = 99; @seen.push($x) }
    is @seen.join(','), '1,2,3', 'a store into an element already bound';
}

{
    my @subs;
    my @s;
    for ^3 -> $i { @s[$i] = $i; @subs.push: { $i * 10 } }
    is @subs.map({ $_() }).join(','), '0,10,20', 'closures still capture each iteration';
}

{
    my @backing = 0 xx 8;
    my @slots := @backing;
    my @w = (^4).map: -> $t {
        start { for ^1000 -> $i { @slots[$t * 2 + ($i +& 1)] = $t * 1000 + $i }; 1 }
    };
    await @w;
    is @slots.join(','), '998,999,1998,1999,2998,2999,3998,3999', 'stores from four threads';
}

{
    my @s = 0 xx 3;
    for ^3 -> $i { @s[$i] = (EVAL '$i') + 100 }
    is @s.join(','), '100,101,102', 'EVAL reads the parameter by name';
}
