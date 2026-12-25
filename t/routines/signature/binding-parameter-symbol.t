use Test;

# X::TypeCheck::Binding::Parameter names the parameter in .symbol, and small
# leftovers of the same laws (#23522).
plan 13;

my $a = "a";
my $one = 1;
sub f(Int $x) { }
try f($a);
is $!.symbol, '$x', 'a scalar parameter';
sub g(Int) { }
try g($a);
is $!.symbol, '<anon>', 'an anonymous one';
sub h(Int :$x) { }
try h(x => $a);
is $!.symbol, '$x', 'a named one';
sub i(\x where Int) { }
try i($a);
is $!.symbol, 'x', 'a sigilless one with a where clause';
sub j(3) { }
try j($one);
is $!.symbol, '<anon>', 'a literal';
sub k(&x) { }
try k($one);
is $!.symbol, '&x', 'a callable one';

{
    my $x = 3;
    my $h = { $x R=> "a" };
    isa-ok $h, Hash, 'a block that holds a reversed pair is a Hash';
    is $h<a>, 3, 'with its key from the right';
}

is &(* == 42).^name, 'WhateverCode', '&( ) finishes a WhateverCode';
is &(* + *).arity, 2, 'whose methods are its own';
ok &(* == 42)(42), 'and which can be called';

multi m(Int $x) { }
multi m(Str $x) { }
is &m.signature.raku, ':(|)', 'the signature of a generated proto';
is &m.raku, 'proto sub m (|) {*}', 'and the proto itself';
