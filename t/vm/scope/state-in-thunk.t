use v6;
use Test;

# A thunk is no block: a `state` variable or a `once` written in it belongs to
# the block around it (#24974).

plan 35;

is (state $a1 = 10)++ xx 3, (10, 11, 12), 'the left side of `xx` with a literal count';
is $a1, 13, 'and the variable is one of the block around';
{
    my $count = 3;
    is (state $n = 10)++ xx $count, (10, 11, 12), 'with a count that is a variable';
}
{
    sub f { (state $n = 10)++ xx 2 }
    is f(), (10, 11), 'in a routine';
    is f(), (12, 13), 'and the next call goes on';
}
{
    my @r;
    for 1..2 { @r.append: (state $n = 10)++ xx 2 }
    is @r, [10, 11, 12, 13], 'in a loop body';
}
{
    my @r;
    for 1..2 { if $_ { @r.append: (state $n = 10)++ xx 2 } }
    is @r, [10, 11, 10, 11], 'in an `if` body, which each iteration enters anew';
}
is-deeply ((state $n = 1)++ xx 2) xx 2, ((1, 2), (3, 4)).Seq, 'a thunk in a thunk';
is { (state $n = 1)++ }() xx 3, (1, 1, 1), 'a block in the thunk is cloned each time';
is (state Int $t = 5)++ xx 3, (5, 6, 7), 'a typed variable';
is ++(state $u) xx 3, (1, 2, 3), 'a variable without an initializer';
is-deeply (state @l = 1, 2).push(3) xx 2, ([1, 2, 3, 3], [1, 2, 3, 3]).Seq, 'an array';
{
    my $ran = 0;
    my @none = (state $n = ++$ran) xx 0;
    is $ran, 0, 'an initializer does not run if the thunk does not';
    my @three = (state $m = ++$ran) xx 3;
    is @three, [1, 1, 1], 'and runs once if it does';
    is $ran, 1, 'only once';
}
{
    my $i = 0;
    is-deeply (++$i, once { ++$i }) xx 3, ((1, 2), (3, 2), (4, 2)).Seq, '`once` in the left side of `xx`';
    my $said = 0;
    sub f { (once { ++$said; 3 }) xx 2 }
    is f(), (3, 3), '`once` in a routine';
    f();
    is $said, 1, 'runs once for all calls';
}
{
    constant K = (state $n = 10)++ xx 2;
    is K, (10, 11), 'in a constant';
}
{
    my @r;
    for 1..3 { @r.push: (gather take (state $n = 10)++)[0] }
    is @r, [10, 11, 12], 'the statement of a `gather`';
    my @b;
    for 1..3 { @b.push: (gather { take (state $n = 10)++ })[0] }
    is @b, [10, 10, 10], 'but not its block';
    my @m = gather take (state $n = 10)++ for ^3;
    is @m, [10, 11, 12], 'with a statement modifier';
}
{
    my @r;
    for 1..3 { @r.push: (start (state $n = 10)++).result }
    is @r, [10, 11, 12], 'the statement of a `start`';
}
{
    my @r;
    for 1..3 { if $_ { ENTER @r.push: (state $n = 10)++ } }
    is @r, [10, 10, 10], 'the statement of an `ENTER` in an `if` body';
    my @w;
    for 1..3 { with $_ { @w.push: try (state $n = 10)++ } }
    is @w, [10, 10, 10], 'the statement of a `try` in a `with` body';
}

# Two variables of one name are two variables, also once a thread has run.
{
    { state $n = 77; $n++ }
    my @r;
    for 1..3 { state $n = 10; @r.push: (start { $n++ }).result }
    is @r, [10, 11, 12], 'a thread does not mix two variables of one name';
}

# The condition of a loop, its step and a modified statement belong to the
# block around the loop too.
{
    sub f { my @s; my $i = 0; @s.push((state $n = 10)++) while $i++ < 3; @s }
    is f(), [10, 11, 12], 'a statement with a `while` modifier';
    is f(), [13, 14, 15], 'and the next call goes on';
    sub b { my @s; my $i = 0; while $i++ < 2 { @s.push: (state $n = 5)++ }; @s }
    b();
    is b(), [5, 6], 'a `while` body starts over';
}
{
    sub f { while (state $n = 0)++ < 3 { }; $n }
    is f(), 4, 'the condition of a `while`';
    is f(), 5, 'and the next call goes on';
}
{
    sub f { my @s; my $i = 0; repeat { @s.push: $i } while (state $n = 0)++ < 2; @s }
    is f(), [0, 0, 0], 'the condition of a `repeat`';
    is f(), [0], 'and the next call goes on';
}
{
    sub f { my @s; loop (my $i = 0; $i < 2; $i++, @s.push((state $n = 5)++)) { }; @s }
    is f(), [5, 6], 'the step of a `loop`';
    is f(), [7, 8], 'and the next call goes on';
}
