use Test;

# `my $x where ...` inside an expression checks its condition, as the
# statement does.

plan 14;

my \Refused = X::TypeCheck::Assignment;

throws-like { if (my $x where * > 3 = 2) { } }, Refused, 'in a condition';
is (do { if (my $x where * > 3 = 5) { $x } }), 5, 'a value that fits';
throws-like { my $y = (my $x where * > 3 = 2) + 1 }, Refused, 'in an operand';
throws-like { if (my Int $x where * > 3 = 2) { } }, Refused, 'with a type: the condition';
throws-like { if (my Int $x where * > 3 = 'a') { } }, Refused, 'with a type: the type';
is (do { if (my Int $x where * > 3 = 7) { $x } }), 7, 'with a type: a value that fits';
throws-like { if (my $x where * > 3 = 7) { $x = 1 } }, Refused, 'a later store';
is (do { if (my $x where * > 3 = 7) { $x = 9; $x } }), 9, 'a later store that fits';
throws-like { my Int $x = 1; { if (my $x where * > 3 = 2.5) { } } }, Refused,
    'beside a typed variable of the name around it';
is (do { my Int $x = 1; { if (my $x where * > 3 = 4.5) { $x } } }), 4.5,
    'whose type does not count';
throws-like { sub f($v) { $v }; f(my $x where * > 3 = 2) }, Refused, 'in an argument';
throws-like { my $limit = 3; if (my $x where { $_ > $limit } = 2) { } }, Refused, 'a condition that reads a variable';
is (do { my @l = (^3).map({ (my $x where * < 5 = $_) + 1 }); @l.join(',') }), '1,2,3', 'in a loop';
throws-like { (^3).map({ (my $x where * < 2 = $_) + 1 }).eager }, Refused, 'in a loop, refused';
