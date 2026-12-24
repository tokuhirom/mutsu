use Test;

# The `new` of a built-in type refuses the arguments rakudo's signature refuses
# (#23740).

plan 43;

sub dies-as(&code, $type, $message, $what) {
    my $error;
    { code(); CATCH { default { $error = $_ } } }
    ok $error ~~ $type && $error.message.contains($message), $what
        or diag "got {$error.^name}: {$error ?? $error.message !! 'no error'}";
}

for Instant, HyperWhatever, WhateverCode, Code, Block, Sub, Method, Regex, Scalar -> \T {
    dies-as { T.new }, X::Cannot::New, "Cannot make a {T.^name} object using .new", "{T.^name}.new";
}

dies-as { Proxy.new }, Exception, "Required named parameter 'FETCH' not passed", 'Proxy without FETCH';
dies-as { Proxy.new(FETCH => { 1 }) }, Exception, "Required named parameter 'STORE' not passed", 'Proxy without STORE';
dies-as { Proxy.new(1) }, Exception, 'expected 1 argument but got 2', 'Proxy with a positional';
dies-as { Lock.new(1) }, Exception, 'expected 1 argument but got 2', 'Lock with a positional';
dies-as { Promise.new(1) }, Exception, 'expected 1 argument but got 2', 'Promise with a positional';

dies-as { Rat.new(1, 2, 3) }, Exception, 'expected 1 to 3 arguments but got 4', 'Rat with three';
dies-as { FatRat.new(1, 2, 3) }, Exception, 'expected 1 to 3 arguments but got 4', 'FatRat with three';
dies-as { Rat.new(1.5, 2) }, X::TypeCheck::Binding::Parameter, "parameter 'nu'; expected Int but got Rat", 'Rat of a Rat';
dies-as { Rat.new(1, "a") }, X::TypeCheck::Binding::Parameter, "parameter 'de'; expected Int but got Str", 'Rat over a Str';
is-deeply Rat.new(4, 6), 2/3, 'a Rat of two Ints';
is-deeply Rat.new(3), 3.0, 'a Rat of one Int';

dies-as { Complex.new(1) }, X::Multi::NoMatch, 'new(Complex:U: Int:D)', 'Complex with one part';
dies-as { Complex.new("1", 1) }, X::Multi::NoMatch, 'new(Complex:U: Str:D, Int:D)', 'Complex of a Str';
is-deeply Complex.new, 0+0i, 'Complex with none';

dies-as { Range.new(1) }, X::Multi::NoMatch, 'new(Range:U: Int:D)', 'Range with one end';
dies-as { Range.new(1i, 2) }, X::Range::InvalidArg, 'Complex objects are not valid endpoints', 'Range from a Complex';

for Channel, Supplier, Capture, Str -> \T {
    dies-as { T.new(1) }, X::Constructor::Positional, "constructor for '{T.^name}' only takes named", "{T.^name} with a positional";
}
for Num, Version, Duration -> \T {
    dies-as { T.new(1, 2) }, X::Constructor::Positional, "constructor for '{T.^name}' only takes named", "{T.^name} with two";
}
is Str.new(value => "abc"), "abc", 'the value of a Str';

dies-as { IntStr.new(1) }, Exception, 'expected 3 arguments but got 2', 'IntStr without its text';
dies-as { IntStr.new("1", "2") }, X::TypeCheck::Binding::Parameter, 'expected Int but got Str', 'IntStr of a Str';
dies-as { RatStr.new(1, "1") }, X::TypeCheck::Binding::Parameter, 'expected Rat but got Int', 'RatStr of an Int';

dies-as { Uni.new(1.5) }, Exception, 'cannot unbox to a native integer', 'Uni of a Rat';

dies-as { Date.new }, Exception, 'Cannot call Date.new with no parameters', 'Date with nothing';
dies-as { Date.new(2020, 5) }, X::Multi::NoMatch, 'new(Date:U: Int:D, Int:D)', 'Date without a day';
dies-as { DateTime.new(:hour(3)) }, Exception, 'with these named parameters: hour', 'DateTime without a year';

is-deeply List.new(1, :a), (1,), 'a named argument is no element of a List';
is-deeply Array.new("a" => 1, :b), ["a" => 1], '... and a positional Pair is one of an Array';
subset Even of Int where * %% 2;
dies-as { Even.new }, Exception, 'You cannot create an instance of this type (Even)', 'a subset';
