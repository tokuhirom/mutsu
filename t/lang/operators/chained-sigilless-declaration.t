use Test;

# `my \a = my \b = 5` (#23368).
plan 4;

my \a = my \b = 5;
is a, 5, 'the outer term';
is b, 5, 'the inner term';
sub f { my \x = 7 }
is f, 7, 'a sigilless declaration as the value of a sub';
is (do { my \y = 8 }), 8, 'and of a block';
