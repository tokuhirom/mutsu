use Test;

# The first assignment to the mainline's `$_` may stand in a block (#24469).

{ $_ = 5 };
is $_, 5, 'a bare block';
{ { $_ = 6 } }
is $_, 6, 'a nested one';
if 1 { $_ = 7 }
is $_, 7, 'the block of an `if`';
given 9 { is $_, 9, 'a topic a `given` sets' }
is $_, 7, '... stays in it';

is EVAL('{ $_ = 5 }; $_'), 5, 'in a unit of its own';
is EVAL('if 1 { $_ = 5 }; $_'), 5, '... with an `if`';
is EVAL('for 1 { $_ .= succ if 0 }; $_ // "none"'), 'none', 'a loop leaves no topic behind';

done-testing;
