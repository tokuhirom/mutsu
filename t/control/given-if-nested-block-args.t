use Test;

# The block of a control statement declares its own `@_` at the first place that
# reads or assigns one. A block written after that place reads the same `@_`, a
# block before it has one of its own (#24021).

plan 6;

sub seen(@a) { @a.List.raku }

subtest 'after a read, the inner block has the outer @_' => {
    plan 12;
    my @r;
    if 5 { @r.push: seen @_; if 6 { @r.push: seen @_ } };
    is-deeply @r, ['(5,)', '(5,)'], 'if in if';
    @r = (); if 5 { @r.push: seen @_; if 6 { @r.push: seen @_; if 7 { @r.push: seen @_ } } };
    is-deeply @r, ['(5,)' xx 3], 'three levels';
    @r = (); if 5 { @r.push: seen @_; if 0 { } else { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'else';
    @r = (); if 5 { @r.push: seen @_; with 8 { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'with';
    @r = (); if 5 { @r.push: seen @_; if 6 -> $x { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'a block with a signature';
    @r = (); given 5 { @r.push: seen @_; given 6 { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'given in given';
    @r = (); given 5 { @r.push: seen @_; for 1, 2 { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 3], 'for in given';
    @r = (); given 5 { @r.push: seen @_; unless 0 { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'unless in given';
    @r = (); $_ = 5; given 6 { @r.push: seen @_; when 5 { @r.push: seen @_ } };
    is-deeply @r, ['(6,)' xx 2], 'when in given';
    @r = (); while 5 { @r.push: seen @_; if 6 { @r.push: seen @_ }; last };
    is-deeply @r, ['(5,)' xx 2], 'if in while';
    @r = (); for 5 { @r.push: seen @_; if 6 { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'if in for';
    @r = (); if 5 { @r.push: seen @_; repeat { @r.push: seen @_ } while 0 };
    is-deeply @r, ['(5,)' xx 2], 'repeat in if';
}

subtest 'blocks that take no arguments' => {
    plan 4;
    my @r;
    given 5 { @r.push: seen @_; do { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'do';
    @r = (); given 5 { @r.push: seen @_; { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'a bare block';
    @r = (); if 5 { @r.push: seen @_; try { @r.push: seen @_ } };
    is-deeply @r, ['(5,)' xx 2], 'try';
    @r = (); if 5 { @r.push: seen @_; loop { @r.push: seen @_; last } };
    is-deeply @r, ['(5,)' xx 2], 'loop';
}

subtest 'closures' => {
    plan 5;
    given 5 { @_; my &f = { @_ }; is-deeply f().List, (5,), 'a block after the read' };
    given 5 { @_; my &f = -> { @_ }; is-deeply f().List, (5,), 'a pointy block' };
    if 5 { my &f = { @_ }; is-deeply (f(3).List, @_.List), ((3,), (5,)), 'a block before the read' };
    if 5 { @_; is-deeply (1, 2).map({ @_[0] }).List, (5, 5), 'the block of a map' };
    my &f; if 5 { @_; &f = { @_ } };
    is-deeply f().List, (5,), 'called after the block has ended';
}

subtest 'before a read, each block has its own' => {
    plan 3;
    my @r;
    if 5 { if 6 { @r.push: seen @_ }; @r.push: seen @_ };
    is-deeply @r, ['(6,)', '(5,)'], 'the inner one first';
    @r = (); sub later { if 5 { @r.push: seen @_ }; @r.push: seen @_ }; later 1, 2;
    is-deeply @r, ['(5,)', '(1, 2)'], 'in a routine';
    @r = (); sub both { @r.push: seen @_; if 5 { @r.push: seen @_ } }; both 1, 2;
    is-deeply @r, ['(1, 2)' xx 2], 'a routine that has read it';
}

subtest 'an assignment declares it too' => {
    plan 5;
    my @r;
    if 5 { @_ = 7, 8; if 6 { @r.push: seen @_ } };
    is-deeply @r, ['(7, 8)'], 'in an if';
    @r = (); given 5 { @_ = 7, 8; if 6 { @r.push: seen @_ } };
    is-deeply @r, ['(7, 8)'], 'in a given';
    @r = (); for 5 { @_ = 7, 8; if 6 { @r.push: seen @_ } };
    is-deeply @r, ['(7, 8)'], 'in a for';
    @r = (); sub f { @_ = 7, 8; if 6 { @r.push: seen @_ } }; f 1;
    is-deeply @r, ['(7, 8)'], 'in a routine';
    @r = (); if 5 { @_; if 6 { @_ = 7, 8 }; @r.push: seen @_ };
    is-deeply @r, ['(7, 8)'], 'an inner block assigns the outer one';
}

subtest 'a block with a declaration gives its value' => {
    plan 3;
    my $if = do if 5 { my $x = 1; @_.List };
    is-deeply $if, (5,), 'if';
    my $else = do if 0 { 1 } else { my $x = 1; @_.List };
    is-deeply $else, (0,), 'else';
    my $given = do given 5 { my $x = 1; @_.List };
    is-deeply $given, (5,), 'given';
}
