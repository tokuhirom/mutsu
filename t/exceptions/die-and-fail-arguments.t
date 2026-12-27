use v6;
use Test;

# What `die` and `fail` do with several arguments, and with named ones (#24736).

plan 24;

{
    try die 1, "b", 3;
    is $!.message, '1b3', 'die with three arguments';
    isa-ok $!.payload, Capture, '... has them as a Capture';
    is-deeply $!.payload.list, (1, "b", 3), '... in order';
}
{
    sub f { fail 1, "b", 3 }
    my $e = f().exception;
    is $e.message, '1b3', 'fail with three arguments';
    isa-ok $e.payload, Capture, '... has them as a Capture';
    is $e.payload.elems, 3, '... all of them';
}
{
    try die (1, 2);
    is-deeply $!.payload, (1, 2), 'one List is one argument';
    is $!.message, '1 2', '... and its text';
}
{
    my @parts = "a", "b";
    try die |@parts;
    is $!.message, 'ab', 'die |@parts';
    sub f { fail |@parts }
    is f().exception.message, 'ab', 'fail |@parts';
}

for ('die "a", :b', 'die :b', 'die "a", b => 1', 'die("a", :b)', 'my $x = die "a", :b') -> $code {
    throws-like $code, X::Multi::NoMatch, $code, message => /'Cannot resolve caller die('/;
}
for ('fail "a", :b', 'fail :b', 'fail("a", :b)') -> $code {
    throws-like "sub f \{ $code }; f", X::Multi::NoMatch, $code, message => /'Cannot resolve caller fail('/;
}
{
    try die (:b);
    is-deeply $!.payload, :b.Pair, 'a Pair in parentheses is positional';
}

{
    sub f { fail X::AdHoc }
    is f().exception.message, 'Failed with undefined X::AdHoc', 'fail with a type object';
    try die X::AdHoc;
    is $!.message, 'Died with undefined X::AdHoc', 'die with a type object';
}

{
    try die "x", :without-backtrace;
    is $!.message, 'x', 'die :without-backtrace';
    my $proc = run $*EXECUTABLE, '-e', 'die "gone", :without-backtrace', :out, :err;
    is $proc.err.slurp(:close), "gone\n", '... reports the message alone';
}

{
    my $supply = supply { die "x" };
    try $supply.wait;
    is $!.^name, 'X::AdHoc+{X::Await::Died}', 'Supply.wait throws as await does';
}
