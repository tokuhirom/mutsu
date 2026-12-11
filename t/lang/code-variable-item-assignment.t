use Test;

plan 8;

my &code;
my $assigned = &code = sub { 1 };
is $assigned(), 1, 'a chained assignment yields the callable';
is &code(), 1, 'a chained assignment writes the code variable';

my @items = [&code = sub { 5 }];
is @items[0](), 5, 'a code assignment is an array element';
is &code(), 5, 'assignment in an array composer writes the code variable';

sub invoke($callback) { $callback() }
is (invoke &code = sub { 6 }), 6, 'a bare listop receives the assigned callable';

sub use-code($callback, $other) { [$callback(), $other] }
my @result = use-code (&code = sub { 7 }), 11;
is @result[0], 7, 'a listop can receive the assignment result';
is @result[1], 11, 'parentheses keep the next listop argument separate';
is &code(), 7, 'assignment in a listop argument writes the code variable';
