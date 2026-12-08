use Test;

plan 5;

# A routine that returns before reaching its `state` declaration must not
# mark the variable initialized: the next call runs the initializer.
{
    sub f($x) {
        return if $x;
        state $y = 5;
        $y;
    }
    f(1);
    is f(0), 5, 'state initializer runs on the first call that reaches it';
    is f(0), 5, 'and only once';
}

{
    my $runs = 0;
    sub g($x) {
        return 'early' if $x;
        state @a = do { $runs++; <a b> };
        @a.push('c');
        @a.join
    }
    g(1); g(1);
    is g(0), 'abc', 'state array initialized after early returns';
    is g(0), 'abcc', 'state array keeps its value across calls';
    is $runs, 1, 'initializer ran exactly once';
}
