use Test;

# The names of an enum whose list is computed are known in the `EVAL` that
# declares it (#25190).

plan 4;

is EVAL(q[enum E1 (<a1 b1>.reverse); a1.value]), 1, 'a reversed list';
is EVAL(q[enum E2 (<c2 d2> Z=> 5, 6); d2.value]), 6, 'a zipped list';
is EVAL(q[enum E3 <e3 f3>; f3.value]), 1, 'a literal list';
throws-like { EVAL q[enum E4 <g4 h4>; nope4(1)] }, X::Undeclared::Symbols,
    'an undeclared name beside a literal list';
