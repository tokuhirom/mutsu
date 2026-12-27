use v6;
use Test;

# A multi whose `is rw` candidates refuse a call because of the argument's
# missing container.

plan 9;

sub refusal(&call) {
    try call();
    $!.message
}

throws-like 'multi p(Int $a is rw) { }; p(3)', X::TypeCheck::Argument,
    message => /'will never work with any of these multi signatures'/,
    'a literal is refused at compile time';
throws-like 'multi p(int $a is rw) { }; sub f { p(3) }; 1', X::TypeCheck::Argument,
    message => /'will never work with any of these multi signatures'/,
    '... for a native parameter, in a sub never called';
lives-ok { EVAL 'multi p($a is rw, $b) { }; sub f { p(3, 4) }; 1' },
    'a literal beside another argument is left to the dispatcher';

{
    multi store(Int $a is rw) { "rw" }
    my $x = 3;
    is store($x), "rw", 'a variable is taken';
    my $message = refusal { store($x + 1) };
    is $message.lines[0], 'Cannot resolve caller store(Int:D); the following candidates', 'a value is not';
    is $message.lines[1..*], ('match the type but require mutable arguments:', '    (Int $a is rw)'),
        '... and the message says why';
}
{
    multi pair-of($a is rw, Int $b) { "rw" }
    multi pair-of(Str $a) { "str" }
    my $message = refusal { pair-of(3 + $*PID, 4) };
    ok $message.contains("require mutable arguments:\n    (\$a is rw, Int \$b)"), 'the candidate that would match';
    ok $message.contains("The following do not match for other reasons:\n    (Str \$a)"), 'the one that would not';
    $message = refusal { pair-of(3 + $*PID, "a") };
    ok $message.contains("none of these signatures match"), 'a type that does not match says so';
}
