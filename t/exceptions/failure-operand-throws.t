use Test;

# An unhandled Failure throws where an operator reads it: prefix `+` and `^`
# answered 0, `max` and `min` the other operand (#24077).

plan 13;

sub failed { fail 'nothing here' }

for '+$f'      => -> $f { +$f },
    '-$f'      => -> $f { -$f },
    '^$f'      => -> $f { ^$f },
    '$f max 3' => -> $f { $f max 3 },
    '3 max $f' => -> $f { 3 max $f },
    '$f min 3' => -> $f { $f min 3 },
    '3 min $f' => -> $f { 3 min $f },
    '$f + 1'   => -> $f { $f + 1 } {
    my $f = failed;
    my $shown = 'none';
    { .value()($f); CATCH { default { $shown = .message } } }
    is $shown, 'nothing here', .key;
}

is (try +failed()) // 'undefined', 'undefined', 'under try';
is $!.message, 'nothing here', 'which keeps the exception';
throws-like { +(7 mod 0) }, X::Numeric::DivideByZero, 'mod by zero';

{
    my $f = failed;
    $f.so;
    lives-ok { +$f }, 'a handled one is a number';
    is ($f max 3), 3, 'and is passed over by max';
}
