use Test;

# `callframe(1).code` of a sub declared in a block is that sub, not the routine
# around the block (#24206).
plan 5;

sub caller-code { callframe(1).code }

{
    sub count-down($n) { $n > 0 ?? ("$n", |(caller-code()($n - 1))) !! 'end' }
    is count-down(2).join(' '), '2 1 end', 'the code object can be called again';

    sub two-parameters($a, $b) { caller-code().arity }
    is two-parameters(1, 2), 2, 'it has the signature of the sub';
}

sub outer(:$offset) {
    my $base = 10;
    {
        sub inner($n) { $n > 0 ?? ($n + $base + $offset, |caller-code()($n - 1)) !! 'end' }
        inner(2);
    }
}
is outer(offset => 100).join(' '), '112 111 end', 'its body sees the variables around the block';

{
    sub outer-name { callframe(2).code.name }
    sub middle { outer-name }
    sub first-caller($) { middle }
    is first-caller(1), 'first-caller', 'an outer frame answers its own sub too';
}

{
    sub names { callframe(0).code.name, callframe(1).code.name }
    sub calls-names { names }
    is calls-names().join(' '), 'names calls-names', 'the running frame and its caller differ';
}
