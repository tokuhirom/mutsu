use Test;

# What `...` and `!!!` were given is the message as it is, their backtrace starts
# where they stand, and `warn` of a type object warns about it (#24348).

plan 12;

{ try { ... 5 }; is-deeply $!.message, 5, '`...` keeps an Int' }
{ try { !!! [1, 2] }; is-deeply $!.message, [1, 2], '`!!!` keeps an Array' }
{ try { ... Any }; cmp-ok $!.message, '=:=', Any, '`...` keeps a type object' }
{ try { ... Any }; is $!.gist.lines[0], 'Died with X::StubCode', 'which is no text' }
{ try { ... }; is $!.message, 'Stub code executed', 'no message' }

sub stub { ... 'later' }
my $failure = stub;
isa-ok $failure, Failure, 'a stub fails';
is $failure.exception.message, 'later', 'with its message';
{
    try $failure.sink;
    like $!.gist, /'in sub stub at'/, 'and its backtrace names the routine';
    $failure.so;
}

my @warnings;
{
    warn Int;
    warn Str, 'a';
    CONTROL { when CX::Warn { @warnings.push: .message.lines[0]; .resume } }
}
is @warnings.elems, 4, 'a type object in warn warns by itself';
is @warnings[0], 'Use of uninitialized value of type Int in string context.', 'about its type';
is @warnings[1], "Warning: something's wrong", 'then the empty message';
is @warnings[3], 'a', 'and the other parts are the message';
