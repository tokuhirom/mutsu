use Test;

# Assignments and declarations as part of an expression (#26136).

plan 10;

subtest 'a declaration under `do` is of the scope around it' => {
    plan 8;
    my $r = do my $x = 1, 2;
    is $x, 1, 'the variable of `do my $x = 1, 2`';
    is-deeply $r, $(1, 2), '... and its value';
    $r = do my @s .= new(1, 2);
    is-deeply @s, [1, 2], '`do my @s .= new(1, 2)`';
    $r = do my @t = 1, 2 if 1;
    is-deeply @t, [1, 2], '`do my @t = 1, 2 if 1`';
    $r = do my Int $i .= new(4), 5;
    is $i, 4, '`do my Int $i .= new(4), 5`';
    is-deeply $r, $(4, 5), '... and its value';
    $r = do my $a = 0 or 7;
    is $a, 0, '`do my $a = 0 or 7`';
    is $r, 7, '... and its value';
}

subtest 'the value of `do @a = ...` is the array' => {
    plan 3;
    my @v;
    my $r = do @v = 1, 2;
    $r.push: 3;
    is-deeply @v, [1, 2, 3], 'an array';
    my %h;
    $r = do %h = a => 1;
    $r<b> = 2;
    is-deeply %h, {:a(1), :b(2)}, 'a hash';
    my $x;
    is (do $x = 5), 5, 'a scalar';
}

subtest '`.=` and a list' => {
    plan 4;
    my $d = 3;
    my $r = do { $d .= succ, 5 };
    is-deeply $r, $(4, 5), 'the last statement of a block';
    sub f { $d .= succ, 6 }
    is-deeply f(), (5, 6), '... of a sub';
    my @v = 3;
    $r = do { @v .= map(* + 1), 5 };
    is-deeply $r, $([4], 5), '... of an array';
    is-deeply [my @s .= new(1, 2),], [[1, 2],], 'a declaration and a trailing comma';
}

subtest 'an infix after a `.=` declaration' => {
    plan 12;
    my $seen = '';
    my Int $a .= new(1) or die;
    is $a, 1, '`or`, true';
    my Int $b .= new(0) or $seen = 'or';
    is $seen, 'or', '`or`, false';
    is $b, 0, '... and the variable';
    my Int $c .= new(0) || ($seen = 'tight');
    is $seen, 'tight', '`||`';
    my Int $d .= new(3) andthen $seen = "then $_";
    is $seen, 'then 3', '`andthen`';
    my @e .= new(1, 2) and $seen = 'and';
    is $seen, 'and', '`and` after an array';
    is-deeply @e, [1, 2], '... and the array';
    my @g .= new(1, 2) && ($seen = '&&');
    is $seen, '&&', '`&&` after an array';
    sub f { my Int $x .= new(0) or 7 }
    is f(), 7, 'the value of a sub';
    my Int $h .= new(0) or $seen = 'modified' if 1;
    is $seen, 'modified', 'with a statement modifier';
    class P { has $.x = 3 }
    my P $p .= new.x == 3 and $seen = 'chain';
    is $seen, 'chain', 'after a method call on the new value';
    is (my P $q .= new.x), 3, 'a method call on it in an expression';
}

subtest 'an array made of a lazy array' => {
    plan 8;
    my @v = 1..*;
    my $r = [@v];
    is $r[3], 4, 'an endless one';
    ok $r.is-lazy, '... is lazy';
    @v[0] = 9;
    is $r[0], 1, '... and has containers of its own';
    my @w = lazy 1, 2;
    is [@w][1], 2, 'one marked `lazy`';
    is [my @x = lazy 1, 2][1], 2, 'one declared there';
    my @y = lazy gather { take 1; take 2 };
    is [@y][1], 2, 'one of a gather';
    my @o;
    @o = [@v];
    is @o[2], 3, 'assigned to an array';
    is-deeply [@v][^3], (9, 2, 3), 'with the elements that were read';
}

subtest 'a lazy list assigned in a routine' => {
    plan 5;
    my @v;
    sub f { return @v = lazy 1, 2 }
    is f().^name, 'Array', 'the value is the array';
    is @v.^name, 'Array', 'the variable stays an array';
    @v[0] = 5;
    is-deeply @v[^2], (5, 2), '... whose elements can be assigned';
    my @o = 7, 8;
    my @p := @o;
    sub g { return @o = lazy 1, 2 }
    g;
    is @p[1], 2, 'a bound array sees it';
    is @p.^name, 'Array', '... and is an array';
}

subtest 'a declaration bound in the condition of a loop' => {
    plan 6;
    while my ($a, $b) := (1, 2) { last }
    is $b, 2, 'read after the loop';
    my $n = 0;
    while (my ($c, $d) := (1, $n++)) { last if $n > 2 }
    is $d, 2, '... with the value of the last run';
    while my $e := 5 { last }
    is $e, 5, 'a single variable';
    dies-ok { $e = 6 }, '... which stays readonly';
    my $x = 9;
    for 1..2 { while my $x := 2 { last } }
    $x = 4;
    is $x, 4, 'a variable it hid can be written';
    until !(my $f := 3) { last }
    is $f, 3, 'the condition of `until`';
}

subtest 'a term in the initializer of a loop' => {
    plan 2;
    my @seen;
    loop (my $i = 0, my \s = 7; $i < 2; $i++) { @seen.push: s }
    is-deeply @seen, [7, 7], 'after a variable';
    loop (my \t = 8, my $j = 0; $j < 1; $j++) { @seen.push: t }
    is @seen.elems, 3, 'before a variable';
}

throws-like 'my &f = { 1 }, 2', X::TypeCheck::Assignment, 'a code variable takes the whole list';
lives-ok { EVAL 'my &f = { 1 }; f()' }, '... and one block';
