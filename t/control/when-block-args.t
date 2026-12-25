use Test;

# The block of a `when` is called without arguments: an `@_` in it is an empty
# array of its own, not the one of the code around (#24108).

plan 12;

sub around {
    my @seen;
    given 5 {
        when 5 {
            @seen.push: @_.elems;
            @_.push: 3;
            @seen.push: @_.elems;
        }
    }
    @seen, [@_]
}
is-deeply around(1, 2), ([0, 1], [1, 2]), 'a when block has an empty @_, the routine keeps its own';

sub proceeding {
    given 5 {
        when 5 { @_.push: 3; proceed }
        when Int { @_ = 7, 8 }
    }
    @_
}
is-deeply proceeding(1, 2), [1, 2], 'also when the clause is left by proceed';

sub returning { given 5 { when 5 { @_.push: 3; return @_.elems } }; @_ }
is returning(), 1, 'or by return';
is returning(), 1, 'and each call starts with an empty one';

my @loop;
for 1, 2 {
    when 1 { @_.push: 9; @loop.push: @_.elems }
    when 2 { @loop.push: @_.elems }
}
is-deeply @loop, [1, 0], 'in a loop, each clause has its own';

sub laddered {
    given 5 {
        when 4 { @_.push: 1 }
        when 5 { @_.push: 2; @_.elems }
        default { 0 }
    }
}
is laddered(), 1, 'a chain of clauses with a default';

is-deeply (do given 5 { when 5 { @_.push: 3; @_.Array } }), [3], 'as the value of the clause';

sub shared { @_.elems; given 5 { when 5 { @_.push: 3 } }; @_ }
is-deeply shared(1, 2), [1, 2, 3], 'a routine that has read its @_ before shares it';

# Blocks beside each other
given 5 {
    when 5 {
        my @got;
        if 1 { @got.push: [@_] }
        if 2 { @got.push: [@_] }
        @got.push: [@_];
        is-deeply @got, [[1], [2], []], 'blocks in the clause have their own';
    }
}
if 5 {
    my @got;
    if 1 { @_.push: 2 }
    my &c = { @_ };
    @got.push: [c(4)];
    @got.push: [@_];
    is-deeply @got, [[4], [5]], 'a block after a block with an @_ has its own too';
}
if 5 {
    @_.push: 6;
    my &c = { @_ };
    is-deeply [c()], [5, 6], 'one after the first read shares it';
}
given 5 {
    when 5 { is ({ @_.elems })(1, 2, 3), 3, 'a closure in the clause takes its arguments' }
}
