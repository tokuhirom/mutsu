use Test;

plan 38;

# A metaoperator over `.` or `:=` is refused, and the exception says why.
sub refused($code, $operator, $meta, $dba, $reason = 'too fiddly') {
    try EVAL $code;
    my $e = $!;
    isa-ok $e, X::Syntax::CannotMeta, $code;
    is $e.message, "Cannot $meta $operator because $dba operators are $reason", '... its message';
    is-deeply ($e.operator, $e.meta, $e.dba, $e.reason), ($operator, $meta, $dba, $reason),
        '... its attributes';
}

refused '3 R. foo', '.', 'reverse the args of', 'dotty-infix';
refused '3 !. foo', '.', 'negate', 'dotty-infix';
refused '3 X. foo', '.', 'cross with', 'dotty-infix';
refused '3 Z. foo', '.', 'zip with', 'dotty-infix';
refused '3 R.= foo', '.=', 'reverse the args of', 'dotty-infix';
refused 'my $x; 5 R:= $x', ':=', 'reverse the args of', 'list assignment';
refused 'my $x; $x X:= 5', ':=', 'cross with', 'list-infix';
refused 'my $x; $x Z:= 5', ':=', 'zip with', 'list-infix';
refused 'my $x; $x !:= 5', ':=', 'negate', 'list assignment', 'not iffy enough';
refused '3 !+ 4', '+', 'negate', 'additive', 'not iffy enough';
refused '3 !div 4', 'div', 'negate', 'multiplicative', 'not iffy enough';
refused '3 !x 4', 'x', 'negate', 'replication-x', 'not iffy enough';

# A number followed by a letter that is no digit of its base.
throws-like { EVAL '0xⅷ' }, X::Syntax::Confused, '0x and a Roman numeral';
throws-like { EVAL '0oⅷ' }, X::Syntax::Confused, '0o and a Roman numeral';
