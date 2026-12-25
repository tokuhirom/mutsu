use Test;

# `pop`, `shift`, `splice` take an `@` parameter and `push` and its family grow
# an Array or an undefined container (#24121). Everything else is refused, where
# mutsu once went on as if an element had been taken.

plan 30;

sub refused(&code, Exception:U $type, Str $text, Str $what) {
    my $error;
    { code(); CATCH { default { $error = $_ } } }
    ok $error ~~ $type && $error.message.starts-with($text), $what
        or diag "got {$error.^name}: {$error ?? $error.message !! 'no error'}";
}

for (&pop, 'pop'), (&shift, 'shift') -> (&take, $name) {
    refused { take((1, 2)) }, X::Immutable, "Cannot call '$name' on an immutable 'List'", "$name of a List";
    refused { take(1..3) }, X::Immutable, "Cannot call '$name' on an immutable 'Range'", "$name of a Range";
    refused { take((1 ... 3)) }, X::Immutable, "Cannot call '$name' on an immutable 'List'", "$name of a Seq";
    refused { take(slip(1, 2)) }, X::Immutable, "Cannot call '$name' on an immutable 'List'", "$name of a Slip";
    refused { take({ a => 1 }) }, X::Multi::NoMatch, "Cannot resolve caller $name\(Hash:D)", "$name of a Hash";
    refused { take(set(1)) }, X::Multi::NoMatch, "Cannot resolve caller $name\(Set:D)", "$name of a Set";
}
refused { pop (1, 2) }, X::Immutable, "Cannot call 'pop' on an immutable 'List'", 'pop as a list operator';
refused { splice((1 ... 3), 0, 1) }, X::Multi::NoMatch, 'Cannot resolve caller splice(List:D, Int:D, Int:D)', 'splice of a Seq';

throws-like 'pop 3', X::TypeCheck::Argument, 'pop of a literal is a compile-time error',
    message => /'Calling pop(Int) will never work with any of these multi signatures:' \s+ '(@a)'/;
throws-like 'splice "a", 0, 1', X::TypeCheck::Argument, 'splice of a literal is a compile-time error',
    message => /'Calling splice(Str, Int, Int) will never work'/;
is EVAL('sub pop($n) { $n + 1 }; pop 3'), 4, 'a sub of the program is judged by its own signature';

for <push append unshift prepend> -> $name {
    my &grow = ::("&$name");
    refused { grow((1 ... 3), 4) }, X::Multi::NoMatch, "Cannot resolve caller $name\(Seq:D: Int:D)", "$name to a Seq";
}
refused { (1 => 2).push(3) }, X::Multi::NoMatch, 'Cannot resolve caller push(Pair:D: Int:D)', 'the method on a Pair';
refused { slip(1, 2).push(3) }, X::Immutable, "Cannot call 'push' on an immutable 'List'", 'the method on a Slip';
throws-like 'push(Any, 1); 1', X::Assignment::RO, 'a type object is no container';

is pop(Buf.new(1, 2)), 2, 'pop of a Buf';
is shift(Buf.new(1, 2)), 1, 'shift of a Buf';
is pop([1, 2]), 2, 'pop of an array no variable holds';
class Stack does Positional { method pop { 42 } }
is pop(Stack.new), 42, 'pop calls the method of a Positional class';

{
    my @a = 1, 2, 3;
    my &take = &shift;
    take(@a);
    is-deeply @a, [2, 3], 'a routine value changes the caller\'s array';
}
{
    my $u;
    push $u;
    is-deeply $u, [], 'push with no value still makes the container';
}
