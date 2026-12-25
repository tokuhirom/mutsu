use Test;

# What a `.map` or `.grep` block assigns to `$_` goes into the element, so the
# element's declared type decides whether it may.

plan 36;

sub refuses(&code, Str $why, Str $message) {
    my $died = '';
    { code(); CATCH { default { $died = .message } } }
    ok $died.contains($message), $why or diag "got: $died.raku()";
}

{
    my Int @a = 1, 2;
    refuses { @a.map({ $_ = "x" }).eager }, '.map into an Int array refuses a Str', 'expected Int but got Str';
    is-deeply @a.List, (1, 2), '... and the array keeps its values';
    refuses { @a.grep({ $_ = "7" }).eager }, '.grep into an Int array refuses a Str', 'expected Int but got Str';
    is-deeply @a.List, (1, 2), '... and the array keeps its values';
    refuses { @a.map({ s/1/x/ }).eager }, 's/// in .map is a write as well', 'expected Int but got Str';
    refuses { @a.map({ tr/1/x/ }).eager }, '... and so is tr///', 'expected Int but got Str';
    refuses { for @a { s/1/x/ } }, 's/// in a for loop checks too', 'expected Int but got Str';
    refuses { for @a { tr/1/x/ } }, '... as does tr///', 'expected Int but got Str';
    is-deeply @a.List, (1, 2), 'none of them changed the array';
    @a.map({ $_ += 5 }).eager;
    is-deeply @a.List, (6, 7), 'a value of the type is stored';
}

{
    my Int:D @a = 1, 2;
    refuses { @a.map({ $_ = Int }).eager }, 'a :D element refuses a type object', 'expected Int:D';
}

{
    my Int() @a = 1, 2;
    @a.map({ $_ = "7" }).eager;
    is-deeply @a[0], 7, 'a coercion type converts what the block assigns';
}

{
    my int @a = 1, 2;
    refuses { @a.map({ $_ = "x" }).eager }, 'a native array refuses a Str', 'x';
    my int8 @b = 1, 2;
    @b.map({ $_ = 300 }).eager;
    is-deeply @b.List, (44, 44), 'a native element wraps to its width';
}

{
    my Int @a[2; 2] = (1, 2), (3, 4);
    refuses { @a.map({ $_ = "x" }).eager }, 'a shaped array refuses a Str', 'expected Int but got Str';
    my Int @b[2; 2] = (1, 2), (3, 4);
    @b.map({ $_++ }).eager;
    is @b[1; 1], 5, '... and stores an Int';
}

{
    my class A {
        has Int @.x = 1, 2;
        method m { @!x.map({ $_ = "q" }).eager }
    }
    refuses { A.new.m }, 'an attribute array checks too', 'expected Int but got Str';
}

# Shaped arrays take a hash's pairs.
{
    my %h = a => 1;
    my @a[1] = %h;
    is-deeply @a[0], (a => 1), 'a shaped array is filled with the pairs of a hash';
}

{
    sub f { state Int @a[2]; @a[0] = 5; @a }
    is-deeply f()[1], Int, 'an unset element of a typed shaped state array is the type';
}

# Any's own subscript methods.
{
    my $x;
    is-deeply $x.AT-POS(1), Any, 'AT-POS on an undefined variable reads an unset element';
    nok $x.defined, '... and creates nothing';
    my Int $i;
    is-deeply $i.AT-POS(3), Any, '... for a typed variable as well';
    isa-ok Any.AT-POS(1), Failure, 'a type object itself has only element 0';
    is-deeply Int.AT-POS(0), Int, '... which is the type object';
}

{
    my class A { }
    for 5, 'Int', "a", 'Str', A.new, 'A', (1..3), 'Range', (1, 2), 'List' -> $value, $name {
        my $f = $value.DELETE-POS(1);
        is $f.exception.message, "Can not remove elements from a $name", "$name has no element to remove";
        $f.so;
    }
    my $f = 5.DELETE-KEY("a");
    is $f.exception.message, 'Can not remove values from a Int', 'DELETE-KEY fails on a value';
    is-deeply Int.DELETE-KEY("a"), Nil, 'DELETE-KEY of a type object is Nil';
    is-deeply A.DELETE-POS(0), Nil, 'DELETE-POS of a type object is Nil';
    refuses { my class M is Mu { }; M.new.DELETE-POS(0) }, 'a class that is no Any has no such method', 'No such method';
}

{
    refuses { utf32.new(65).decode }, 'utf32 names an encoding with no decoder', "Unknown string encoding: 'utf-32'";
    is utf16.new(65).decode, 'A', 'utf16 decodes';
}

is-deeply (1, 2).elems, 2, 'a List is untouched';
