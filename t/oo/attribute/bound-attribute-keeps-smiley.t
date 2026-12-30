use Test;

# The container of an attribute, made by a binding to it, keeps the `:D` / `:U`
# of the declaration.

plan 18;

class C {
    has Int:D $.x is rw = 1;
    has Int:U $.u is rw;
    has Int:D $.d is rw is default(4) = 1;
    has Any:D $.a is rw = 1;
    method nil  { $!x = Nil }
    method type { $!x = Int }
}

sub refused(&code, $what) {
    try code();
    isa-ok $!, X::TypeCheck::Assignment, $what;
}

{
    my $o = C.new;
    my $r := $o.x;
    refused { $o.x = Nil }, 'Nil through the accessor';
    refused { $o.x = Int }, 'the type object through the accessor';
    refused { $r = Nil }, 'Nil through the bound name';
    refused { $r = Int }, 'the type object through the bound name';
    refused { $o.nil }, 'Nil in a method';
    refused { $o.type }, 'the type object in a method';
    is-deeply $o.x, 1, 'the value stays';
    $r = 5;
    is $o.x, 5, 'a defined value is taken';
}

{
    my $o = C.new;
    sub f($a is rw) { $a = Nil }
    refused { f($o.x) }, 'Nil through an `is rw` parameter';
    refused { $o.x = Nil }, 'Nil after the call';
    is-deeply $o.x, 1, 'the value stays';
}

{
    my $o = C.new;
    my $u := $o.u;
    refused { $o.u = 3 }, 'a defined value into a :U attribute';
    $o.u = Nil;
    is-deeply $o.u, Int, 'Nil resets a :U attribute';
}

{
    my $o = C.new;
    my $d := $o.d;
    $o.d = Nil;
    is $o.d, 4, 'Nil gives a :D attribute its default';
    $d = 7;
    $d = Nil;
    is $o.d, 4, '... through the bound name too';
}

{
    my $o = C.new;
    my $a := $o.a;
    refused { $o.a = Nil }, 'Nil into an Any:D attribute';
    refused { $a = Any }, 'Any into an Any:D attribute';
    is-deeply $o.a, 1, 'the value stays';
}
