use Test;

# A parameterized return type is checked as `~~` checks it: an array of `Int`
# is no array of `int`.

plan 6;

sub native(--> Array[int])        { Array[Int].new(1) }
sub positional(--> Positional[int]) { Array[Int].new(1) }
sub fits(--> Array[int])          { Array[int].new(1) }
sub typed(--> Array[Int])         { my Int @a = 1, 2; @a }
sub untyped(--> Array[Int])       { [1, 2] }
sub wider(--> Positional[Cool])   { my Int @a = 1, 2; @a }

throws-like { native() }, X::TypeCheck::Return, 'Array[Int] for Array[int]';
throws-like { positional() }, X::TypeCheck::Return, 'Array[Int] for Positional[int]';
is fits().^name, 'Array[int]', 'Array[int] passes';
is-deeply typed().elems, 2, 'Array[Int] passes';
throws-like { untyped() }, X::TypeCheck::Return, 'an untyped array does not';
is wider().elems, 2, 'an element type below the declared one passes';
