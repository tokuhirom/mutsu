use Test;

# A built-in routine called with a number of arguments it does not take is
# still known: the error names the arity (#23218).
plan 16;

sub message(&code) { try code(); $!.?message // 'lived' }

my $x = 1;
is message({ chars $x, 2 }), 'Too many positionals passed; expected 1 argument but got 2', 'one too many';
is message({ &chars($x, 2) }), 'Too many positionals passed; expected 1 argument but got 2', 'through the code object';
is message({ chars |() }), 'Too few positionals passed; expected 1 argument but got 0', 'none';
is message({ exp $x, 2, 3 }), 'Too many positionals passed; expected 1 or 2 arguments but got 3', 'an optional one';
is message({ comb $x }), 'Too few positionals passed; expected 2 or 3 arguments but got 1', 'one too few';
is message({ defined $x, 3 }), 'Too many positionals passed; expected 1 argument but got 2', 'defined';

sub compile-message($code) { try EVAL $code; $!.?message // 'lived' }

is compile-message('chars 1, 2'),
    'Calling chars(Int, Int) will never work with signature of the proto ($, *%)',
    'refused at compile time when the argument types are known';
is compile-message('defined Int, Str'),
    'Calling defined(Int, Str) will never work with signature of the proto (Mu, *%)',
    'a type in the proto';
is compile-message('abs()'),
    'Calling abs() will never work with signature of the proto ($, *%)',
    'without arguments';
is compile-message('sub never { atan2 1, 2, 3 }'),
    'Calling atan2(Int, Int, Int) will never work with signature of the proto ($, $?, *%)',
    'in a routine that is not called';
{
    try EVAL 'chars 1, 2';
    isa-ok $!, X::TypeCheck::Argument, 'the compile error';
}
is compile-message('my $y = 1; $y = chars("a", $y)'),
    'Too many positionals passed; expected 1 argument but got 2',
    'an argument of no known type leaves it to run time';

{
    sub chars($a, $b) { "own $a $b" }
    is chars(1, 2), 'own 1 2', 'a sub of the name is what the call means';
    is EVAL('chars 1, 2'), 'own 1 2', 'in an EVAL too';
}
{
    my &abs = { $^a + $^b };
    is abs(1, 2), 3, 'and so is a code variable';
}
is (<a b> ==> elems), 2, 'a feed adds an argument';
