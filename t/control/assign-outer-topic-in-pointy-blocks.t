use Test;

# A block with a written signature has no `$_` of its own: `$_` in it is the
# one around it, to read and to assign (#24094).

plan 6;

subtest 'given, with, without' => {
    plan 14;
    $_ = 3; given 5 -> $a { $_ = 8 };
    is $_, 8, 'given';
    $_ = 3; with 5 -> $a { $_ = 8 };
    is $_, 8, 'with';
    $_ = 3; without Any -> $a { $_ = 8 };
    is $_, 8, 'without';
    $_ = 3; with Any { } else -> $a { $_ = 8 };
    is $_, 8, 'the else of a with';
    $_ = 3; given 5 -> Int $a { $_ = 8 };
    is $_, 8, 'a typed parameter';
    $_ = 3; given 5 -> $a is copy { $_ = 8; $a++ };
    is $_, 8, 'a copied parameter';
    $_ = 3; given (1, 2) -> ($a, $b) { $_ = $a + $b + 5 };
    is $_, 8, 'a sub-signature';
    $_ = 3; given 5 { $_ = $^a };
    is $_, 5, 'a placeholder';
    $_ = 3; given 5 { $_ = @_[0] };
    is $_, 5, 'the arguments in @_';
    $_ = 3; my $r = do given 5 -> $a { $_ = 8; $a };
    is-deeply ($_, $r), (8, 5), 'a given that gives a value';
    my $v = 1; $_ = 3; given $v -> $a is rw { $_ = 8; $a++ };
    is-deeply ($_, $v), (8, 2), 'an rw parameter still writes to the topic';
    $_ = 3; my $seen; given 5 -> $a { $_++; $seen = $_ };
    is-deeply ($_, $seen), (4, 4), 'the block sees its own assignment';
    $_ = 'abc'; given 'b' -> $a { s/$a/x/ };
    is $_, 'axc', 'a substitution';
    $_ = 3; try given 5 -> Str $a { $_ = 8 };
    is $_, 3, 'a parameter that does not bind leaves it alone';
}

subtest 'for' => {
    plan 15;
    $_ = 3; for 1, 2 -> $a { $_ += $a };
    is $_, 6, 'a list';
    $_ = 3; for 1..2 -> $a { $_ += $a };
    is $_, 6, 'a range';
    $_ = 3; for (1 ... *) -> $a { $_ += $a; last if $a == 2 };
    is $_, 6, 'a lazy list';
    $_ = 3; for 1, 2, 3, 4 -> $a, $b { $_ += $a * $b };
    is $_, 17, 'two parameters';
    $_ = 3; for (1, 2), (3, 4) -> ($a, $b) { $_ += $a * $b };
    is $_, 17, 'a sub-signature';
    $_ = 3; for 1, 2 { $_ += $^a };
    is $_, 6, 'a placeholder';
    $_ = 3; for 1, 2 -> *@a { $_ += @a[0] };
    is $_, 6, 'a slurpy parameter';
    my @a = 1, 2; $_ = 3; for @a <-> $a { $_ += $a; $a++ };
    is-deeply ($_, @a), (6, [2, 3]), 'an rw parameter';
    $_ = 3; my @r = do for 1, 2 -> $a { $_ += $a; $a };
    is-deeply ($_, @r), (6, [1, 2]), 'a for that gives a list';
    $_ = 3; for 1, 2 -> $a { $_ += $a; last };
    is $_, 4, 'last';
    $_ = 3; for 1, 2 -> $a { $_ += $a; next };
    is $_, 6, 'next';
    $_ = 3; try { for 1, 2 -> $a { $_ += $a; die } };
    is $_, 4, 'an exception keeps what was assigned';
    $_ = 3; for 1, 2 -> $a { for 5, 6 { my $x = $_ }; $_ += $a };
    is $_, 6, 'after an inner loop with its own $_';
    $_ = 3; for 1, 2 -> $_ { my $x = $_ };
    is $_, 3, 'a parameter named $_ is the block\'s own';
    $_ = 3; for 1, 2 { my $x = $_ };
    is $_, 3, 'and so is that of a block without a signature';
}

subtest 'phasers' => {
    plan 5;
    $_ = 3; for 1, 2 -> $a { FIRST $_ = 6; LAST $_++ };
    is $_, 7, 'FIRST and LAST of a for';
    $_ = 3; for 1, 2 -> $a { NEXT $_++; LEAVE $_++ };
    is $_, 7, 'NEXT and LEAVE of a for';
    $_ = 3; while 1 -> $a { LAST $_++; last };
    is $_, 4, 'LAST of a while';
    $_ = 3; given 5 -> $a { ENTER $_++; LEAVE $_++ };
    is $_, 5, 'ENTER and LEAVE of a given';
    my $l; for 1, 2 { LAST $l = $_ };
    is $l, 2, 'LAST of a for with its own $_ sees the last one';
}

subtest 'an enclosing topic keeps its container' => {
    plan 5;
    my @a = 5, 6; for @a { for 1, 2 -> $a { $_ += $a } };
    is-deeply @a, [8, 9], 'a for in a for';
    @a = 5, 6; for @a { given 2 -> $a { $_ += $a } };
    is-deeply @a, [7, 8], 'a given in a for';
    my $x = 1; given $x { given 2 -> $a { $_ += $a } };
    is $x, 3, 'a given in a given';
    $x = 1; $_ = 3; given $x -> $a { given 2 -> $b { $_ = 8 } };
    is-deeply ($_, $x), (8, 1), 'through two blocks';
    my @b = 1, 2; for @b { when 1 { given 5 -> $a { $_ = 9 } } };
    is-deeply @b, [9, 2], 'inside a when';
}

subtest 'closures' => {
    plan 3;
    my &f; $_ = 3; given 5 -> $a { &f = -> { $_ } }; $_ = 4;
    is f(), 4, 'a closure in a given reads the outer $_';
    my @f; $_ = 3; for 1, 2 -> $a { @f.push: -> { $_ } }; $_ = 4;
    is-deeply @f.map({ .() }).List, (4, 4), 'and one in a for';
    $_ = 3; given 5 -> $a { my &g = -> { $_ = 9 }; g() };
    is $_, 9, 'a closure assigns it';
}

subtest 'the $_ of a routine' => {
    plan 4;
    sub a($_ is copy) { given 5 -> $a { $_ += $a }; $_ }
    is a(3), 8, 'a given in a sub whose parameter is $_';
    sub b($_ is copy) { for 1, 2 -> $a { $_ += $a }; $_ }
    is b(3), 6, 'a for';
    sub c { given 5 -> $a { $_ = 9 }; $_ }
    $_ = 1;
    is c(), 9, 'the own $_ of a sub';
    is $_, 1, 'which is not that of its caller';
}
