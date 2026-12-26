use Test;

# What a native array says about a value that is none of its elements (#24339).
# This file passes under both mutsu and raku.

plan 38;

my sub refused($code, $text) {
    throws-like $code, Exception, $code, message => /^ $text /;
}
constant $unbox = 'This type cannot unbox to a native';

# `new`
refused 'array[int].new("a")',            "$unbox integer: P6opaque, Str";
refused 'array[int].new(1, 2.5)',         "$unbox integer: P6opaque, Rat";
refused 'array[int].new(1e0)',            "$unbox integer: P6opaque, Num";
refused 'array[int].new((1, 2), 3)',      "$unbox integer: P6opaque, List";
refused 'array[int].new(Int)',            'Cannot unbox a type object (Int) to an int.';
refused 'array[int].new(Nil)',            'Cannot unbox a type object (Any) to an int.';
refused 'array[uint8].new("a")',          "$unbox unsigned integer: P6opaque, Str";
refused 'array[num].new(1)',              "$unbox number: P6opaque, Int";
refused 'array[num].new(Num)',            'Cannot unbox a type object (Num) to a num.';
refused 'array[str].new(1)',              "$unbox string: P6opaque, Int";
refused 'array[str].new(Str)',            'Cannot unbox a type object (Str) to a str.';
refused 'array[int].new(:shape(2), 1, "b")', "$unbox integer: P6opaque, Str";
is array[int].new(1, True, <3>), '1 1 3', 'the values of Int are taken';
is array[int].new(1..3), '1 2 3', 'a Range';
is array[num].new(1e0, 2e0), '1 2', 'the values of Num';
is array[str].new('a'..'c'), 'a b c', 'the values of Str';

# a store of a list
refused 'my int @s; @s = 1, "b"',         "$unbox integer: P6opaque, Str";
refused 'my str @s; @s = "a", 1',         "$unbox string: P6opaque, Int";
refused 'my num @s; @s = 1e0, "b"',       "$unbox number: P6opaque, Str";
refused 'my int @s[2]; @s = 1, "b"',      "$unbox integer: P6opaque, Str";
refused 'my class A { has int @.a }; A.new(a => (1, "x"))', "$unbox integer: P6opaque, Str";

# a store of one element names its position
for 'my int @s; @s[0] = "b"'                               => 'int array element #0; expected int but got Str ("b")',
    'my int @s; my $i = 3; @s[$i] = "b"'                   => 'int array element #3; expected int but got Str ("b")',
    'my str @s; @s[0] = 1'                                 => 'str array element #0; expected str but got Int (1)',
    'my num @s; @s[1] = 3'                                 => 'num array element #1; expected num but got Int (3)',
    'my int @s; @s.ASSIGN-POS(0, "b")'                     => 'int array element #0; expected int but got Str ("b")',
    'my int @s = 1, 2; my @b := @s; @b[1] = "x"'           => 'int array element #1; expected int but got Str ("x")',
    'my $s = array[int].new(1); $s[0] = "x"'               => 'int array element #0; expected int but got Str ("x")',
    'my class A { has int @.a; method m { @!a[0] = "x" } }; A.new.m' => 'int array element #0; expected int but got Str ("x")' {
    throws-like .key, X::TypeCheck, .key, message => "Type check failed in assignment to {.value}";
}
{
    my int @s = 1, 2;
    try @s[1] = 'x';
    is $!.operation, 'assignment to int array element #1', 'the operation of the error';
    is-deeply $!.got, 'x', 'the value it got';
    is @s, '1 2', 'the array keeps its elements';
}

# a shaped array and a loop variable have no such position
refused 'my int @s[2]; @s[0] = "b"',      "$unbox integer: P6opaque, Str";
refused 'my int @s[2;2]; @s[0;1] = "x"',  "$unbox integer: P6opaque, Str";
refused 'my int @s = 1, 2; $_ = "x" for @s', "$unbox integer: P6opaque, Str";

# other arrays name themselves
throws-like 'my Int @s; @s[0] = "b"', X::TypeCheck::Assignment, 'an array of Int',
    message => 'Type check failed for an element of @s; expected Int but got Str ("b")';
throws-like 'my Int @s; @s = 1, "b"', X::TypeCheck::Assignment, 'a list for an array of Int',
    message => 'Type check failed for an element of @s; expected Int but got Str ("b")';
lives-ok { my int @s; @s[1] = 3; @s[0] = True }, 'elements it takes';
