use v6;
use Test;

# An nqp op is only known where `use nqp` (or a MONKEY pragma that brings it
# in) is in effect: rakudo refuses the unit at compile time (#24339).

plan 15;

sub refused(Str $code, Str $op, Str $desc) {
    my $err;
    { EVAL $code; CATCH { default { $err = $_ } } }
    subtest $desc => {
        plan 2;
        like $err.^name, /^ "X::NQP::NotFound"/, 'the type of the error';
        like $err.message, /"Could not find nqp::$op, did you forget 'use nqp;' ?"/, 'its message';
    }
}

refused 'nqp::add_i(1, 2)', 'add_i', 'a call as a statement';
refused 'my $x = 1 + nqp::add_i(1, 2)', 'add_i', 'a call in an expression';
refused 'if 0 { nqp::chars("a") }', 'chars', 'a call that would never run';
refused 'sub f { nqp::add_i 1, 2 }', 'add_i', 'a call without parentheses';
refused '{ use nqp; nqp::add_i(1, 2) }; nqp::add_i(1, 2)', 'add_i', 'the pragma ends with its block';
refused 'use nqp; no nqp; nqp::add_i(1, 2)', 'add_i', '`no nqp` turns it off';

is EVAL('use nqp; nqp::add_i(1, 2)'), 3, '`use nqp` allows it';
is EVAL('use nqp; { nqp::add_i(1, 2) }'), 3, 'also in an inner block';
is EVAL('use nqp; sub f { nqp::add_i(1, 2) }; f'), 3, 'and in a routine';
is EVAL('use MONKEY-GUTS; nqp::add_i(1, 2)'), 3, '`use MONKEY-GUTS` allows it';
is EVAL('use MONKEY; nqp::add_i(1, 2)'), 3, '`use MONKEY` allows it';
is EVAL('"nqp::add_i(1, 2)"'), 'nqp::add_i(1, 2)', 'text in a string is no call';
is EVAL("# nqp::add_i(1, 2)\n5"), 5, 'nor is a comment';

{
    use nqp;
    refused 'nqp::add_i(1, 2)', 'add_i', 'EVAL does not have the pragma of the code around it';
}
ok EVAL('nqp::const::CCLASS_ALPHABETIC') ~~ Int, 'a constant needs no pragma';
