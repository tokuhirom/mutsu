use Test;

# A multi candidate's `where` that dies runs once per dispatch, and its
# exception escapes, as in rakudo: the call path does not resolve the call
# again before raising it (#20035).

plan 9;

my $n = 0;
sub check($x) { $n++; die "boom" if $x eq 'bad'; True }

multi sub f(@s where { check(@s[0]) }) { 'matched' }
multi sub f(@s)                        { 'fallback' }

$n = 0;
throws-like { f(['bad']) }, X::AdHoc, message => 'boom',
    'the where exception escapes the call';
is $n, 1, 'a dying where runs once (plain multi)';

$n = 0;
is f(['ok']), 'matched', 'a where that holds selects its candidate';
is $n, 1, 'a where that holds runs once';

proto sub p(|) {*}
multi sub p(@s where { check(@s[0]) }) { 'matched' }
multi sub p(@s)                        { 'fallback' }

$n = 0;
try { p(['bad']) };
is $n, 1, 'a dying where runs once (trivial proto)';

$n = 0;
my &cf = &f;
try { cf(['bad']) };
is $n, 1, 'a dying where runs once (called through a code value)';

class C {
    multi method m(@s where { check(@s[0]) }) { 'matched' }
    multi method m(@s)                        { 'fallback' }
}

$n = 0;
try { C.m(['bad']) };
is $n, 1, 'a dying where runs once (multi method)';

$n = 0;
my $caught = 0;
{
    f(['bad']);
    CATCH { default { $caught++ } }
}
is $caught, 1, 'an outer CATCH sees the exception once';
is $n, 1, 'and the where ran once';
