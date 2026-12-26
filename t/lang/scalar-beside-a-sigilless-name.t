use Test;

# `$t` and a sigilless `t` are two names: a `my $t` is a variable with a
# container of its own also where a `\t` is in scope (#24385).

plan 8;

{
    my \t = 5;
    my $t = [1, 2];
    my @a = $t;
    is @a.elems, 1, 'an array in a variable is one item';
    is $t.raku, '$[1, 2]', '... and says so';
    is t, 5, 'the sigilless name keeps its value';
}

{
    my \t = (1, 2);
    my $t = (3, 4);
    is $t.raku, '$(3, 4)', 'a list';
    is t.raku, '(1, 2)', '... beside a sigilless one';
}

sub f(\t) { my $t = (3, 4).Seq; $t.raku }
is f(1), '$((3, 4).Seq)', 'beside a sigilless parameter';

{
    my \t = 5;
    my $t = 1;
    $t++;
    is $t, 2, 'the variable can be written';
    my @seen;
    for 1, 2, 3, 4 -> \k, \v { my $k = [k, v]; my @a = $k; @seen.push: @a.elems }
    is @seen, (1, 1), 'inside a loop with sigilless parameters';
}
