use Test;

# A closure whose body reads its creator's variables only through its upvalue
# array, or as `$_`, is built with an env of just those bindings (#23858).
# Every shape below must still see its creator's variables, as they are when it
# runs.

plan 33;

sub made-in-a-routine($i) { -> $x { $x + $i } }
{
    my @c = (1, 2, 3).map({ made-in-a-routine($_) });
    is @c.map({ .(10) }).join(','), '11,12,13', 'a parameter, after the routine returned';
}

{
    my @c;
    for ^3 -> $i { @c.push: -> $x { $x * 10 + $i } }
    is @c.map({ .(1) }).join(','), '10,11,12', 'a loop parameter is per iteration';
}

{
    my @c;
    for ^3 { my $k = $_ * 2; @c.push: * + $k }
    is @c.map({ .(1) }).join(','), '1,3,5', 'a `my` of the loop body, in a WhateverCode';
}

{
    my $k = 1;
    my $c = -> $x { $x + $k };
    $k = 5;
    is $c(1), 6, 'a write after the creation is seen';
    my $set = -> $v { $k = $v };
    $set(20);
    is $c(1), 21, 'and so is a write by a sibling closure';
}

{
    my $k = 1;
    my $c = -> $x { $x + $k };
    sub caller-with-its-own($f) { my $k = 100; $f(1) }
    is caller-with-its-own($c), 2, "the caller's variable of the same name is not read";
}

{
    my @a = 1, 2, 3;
    my %h = a => 1, b => 2;
    my $at  = -> $i { @a[$i] };
    my $key = -> $k { %h{$k} };
    my $lit = -> $i { %h<a> + $i };
    is $at(1), 2, 'an element of a captured array';
    is $key('b'), 2, 'an element of a captured hash';
    is $lit(1), 2, 'a literal key of a captured hash';
    @a[1] = 20;
    @a.push: 4;
    %h<b> = 30;
    is $at(1), 20, 'an element written later';
    is $at(3), 4, 'an element pushed later';
    is $key('b'), 30, 'a value written later';
    @a = 7, 8;
    is $at(1), 8, 'the array assigned later';
    nok $at(9).defined, 'a missing element';
    is @a.elems, 2, 'which reading does not create';
}

{
    my @a is default(42) = 1, 2;
    my %h is default('none');
    my Int @t = 1, 2;
    is (-> $i { @a[$i] })(9), 42, 'the default of a captured array';
    is (-> $k { %h{$k} })('x'), 'none', 'the default of a captured hash';
    is-deeply (-> $i { @t[$i] })(9), Int, 'a missing element of a typed array';
}

{
    my $k = 'v';
    my $c = -> $x { "a$x-$k" };
    $k = 'w';
    is $c(1), 'a1-w', 'an interpolated capture';
    is (-> $x { $x eq 'a' ?? $k !! 'no' })('a'), 'w', 'a capture in a conditional';
    is (-> $a, $b { $a <=> $b || $k })(1, 1), 'w', 'a capture after `||`';
}

{
    my $k = 10;
    my $b = { $_ + $k };
    is $b(1), 11, 'a block: its argument is its topic';
    $_ = 5;
    my $outer = { $_ + $k };
    is $outer(), 15, "without an argument, the topic is its creator's";
    $_ = 6;
    is $outer(), 16, 'as it is when the block runs';
    is (1, 2).map({ $_ + $k }).join(','), '11,12', 'in a map';
    given 100 { is $outer(), 16, "not its caller's topic" }
}

{
    my $k = 2;
    my @got = (1, 2, 3).map: -> $x { (1, 2).map(* + $x * $k).join('-') };
    is @got.join(','), '3-4,5-6,7-8', 'a closure made in a closure';
    sub twice(&f) { -> $x { f(f($x)) } }
    is twice(* + $k)(1), 5, 'a WhateverCode handed to a routine';
}

{
    my $k = 3;
    my $c = -> $x { $x + $k };
    is (start { $c(1) }).result, 4, 'called on another thread';
    is (^4).race(:1batch).map(-> $x { $x + $k }).sort.join(','), '3,4,5,6', 'in a race';
    is (^3).grep(-> $x { $x < $k }).elems, 3, 'in a grep';
    is (3, 1, 2).sort(-> $x { $k - $x }).join(','), '3,2,1', 'as a sort key';
}

{
    my $k = 1;
    my $c = -> $x { $x + $k };
    use MONKEY-SEE-NO-EVAL;
    is EVAL('$c(1)'), 2, 'called from an EVAL';
}
