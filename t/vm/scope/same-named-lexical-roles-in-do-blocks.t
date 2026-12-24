use Test;

# Roles of one name declared in two blocks are two roles, also when the blocks
# are `do` blocks (#23723).

plan 12;

{
    my $p = do { my role T1[::T] { method early { T } }; T1[Int].new };
    my $q = do { my role T1[::T] { method late($v) { $v } }; T1[Int].new };
    is $q.late(3), 3, 'the pun of the second role has its own method';
    is $p.early, Int, 'the pun of the first role keeps its method';
    nok $q.^can('early'), 'the second pun lacks the method of the first';
    nok $p.WHAT === $q.WHAT, 'the puns are two classes';
}

{
    my $x = do { my role T2[::T] { method early { T } }; 5 but T2[Int] };
    my $y = do { my role T2[::T] { method late($v) { $v } }; 5 but T2[Int] };
    is $x.early, Int, 'a mixin of the first role';
    is $y.late(4), 4, 'a mixin of the second role';
}

{
    my $a = do { my role R { method a { 1 } }; R };
    my $b = do { my role R { method b { 2 } }; R };
    nok $a === $b, 'two roles without parameters are not one';
    is $a.new.a, 1, 'the first plain role';
    is $b.new.b, 2, 'the second plain role';
}

{
    sub f { my role T3[::T] { method m { T } }; T3[Int] }
    ok f() === f(), 'one declaration run twice is one role';

    my @r = do {
        my role G[::A] { method q { A } }
        my role G[::A, ::B] { method q { B } }
        G[Int].new.q, G[Int, Str].new.q
    };
    is-deeply @r, [Int, Str], 'two roles of one name in one block are a group';

    my $s = do { my role S { ... }; my role S { method s { 3 } }; S.s };
    is $s, 3, 'a role completes its stub in a do block';
}
