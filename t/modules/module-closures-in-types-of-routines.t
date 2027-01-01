use Test;
use lib 't/lib';
use TypesInRoutines;

# A closure in an attribute default, a method or a parameter default in a
# routine of a module means the variable of that routine, not the one of the
# same name in the module's file or in the program.

plan 33;

my @cases =
    { class-default }, 'O', 'a class attribute default',
    { role-default }, 'O', 'a role attribute default',
    { class-in-block }, 'B', 'a class in a block of the routine',
    { class-in-closure }, 'O', 'a class in a closure',
    { default-writes }, 'OxOx', 'a default that writes the variable',
    { file-default }, 'F', "a default that reads the file's variable",
    { method-closure }, '44', 'a closure in a method',
    { method-default(5) }, 5, "a method's parameter default",
    { Outer.new.f }, 'F', "a class of the file reads the file's variable",
    { Outer.m }, 'M', 'a class in a method',
    { state-in-sub }, 'T', 'a state variable, through a sub',
    { pointy-default }, '==', 'a parameter default that assigns',
    { named-default }, 'O', 'a named parameter default',
    { parameter-default(5) }, 5, 'a parameter of the routine',
    { sub-default }, 'OO', 'a sub with a default and a sub in it';

for @cases -> &code, $expected, $what {
    is code(), $expected, $what;
}
is file-n(), 'F', 'the variable of the file is as it was';

{
    # The same where the program has a variable of the name in a closure.
    my $n = 'P';
    my &around = { $n };
    for @cases -> &code, $expected, $what {
        next if $what ~~ /writes/;
        is code(), $expected, "$what, beside one of the program";
    }
    is default-writes(), 'OxOx', 'the writing default, beside one of the program';
    is file-n(), 'F', 'the variable of the file is still as it was';
    is around(), 'P', 'and so is the one of the program';
}
