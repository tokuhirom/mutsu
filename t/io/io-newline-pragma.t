use v6;
use Test;

# `$?NL` is the compile-time newline, "\n" by default; `use newline`
# changes it for the rest of the enclosing block only.

plan 5;

is $?NL.ords.join(','), '10', 'default $?NL is LF';
{
    use newline :crlf;
    is $?NL.ords.join(','), '13,10', 'use newline :crlf';
}
{
    use newline :cr;
    is $?NL.ords.join(','), '13', 'use newline :cr';
}
{
    use newline :lf;
    is $?NL.ords.join(','), '10', 'use newline :lf';
}
is $?NL.ords.join(','), '10', 'the pragma is block-scoped';
