use Test;

# The sigil of an argument tells its type to the compile-time check of a call
# (#25469): `@v` is Positional, `%v` is Associative, `&v` is Callable. The
# programs below never reach the call.

plan 49;

sub refused($code, $call, $name = $code) {
    throws-like $code, X::TypeCheck::Argument, $name, message => /{ $call } ' will never work with '/;
}

# an only sub
refused 'sub f(Int $x) { }; my @v; if 0 { f(@v) }', 'Calling f(Positional)';
refused 'sub f(Int $x) { }; my %v; if 0 { f(%v) }', 'Calling f(Associative)';
refused 'sub f(Int $x) { }; my &v; if 0 { f(&v) }', 'Calling f(Callable)';
refused 'sub f($x) { }; my @v; if 0 { f(@v, 3) }', 'Calling f(Positional, Int)';
refused 'sub f(@x) { }; my %v; if 0 { f(%v) }', 'Calling f(Associative)';
refused 'sub f(%x) { }; my @v; if 0 { f(@v) }', 'Calling f(Positional)';
refused 'sub f(@x) { }; my &v; if 0 { f(&v) }', 'Calling f(Callable)';
refused 'class C { }; sub f(C $x) { }; my @v; if 0 { f(@v) }', 'Calling f(Positional)';

# element types
refused 'sub f(Int $x) { }; my Str @v; if 0 { f(@v) }', 'Calling f(Positional[Str])';
refused 'sub f(Int $x) { }; my Str %v{Int}; if 0 { f(%v) }', 'Calling f(Associative[Str,Int])';
refused 'sub f(Str @x) { }; my Int @v; if 0 { f(@v) }', 'Calling f(Positional[Int])';
refused 'sub f(Str %x) { }; my Int %v; if 0 { f(%v) }', 'Calling f(Associative[Int])';
refused 'sub f(Array[Str] $x) { }; my Int @v; if 0 { f(@v) }', 'Calling f(Positional[Int])';
refused 'sub f(Int $x) { }; my %v is SetHash; if 0 { f(%v) }', 'Calling f(SetHash)';

# where the variable comes from
refused 'sub f(Int $x) { }; sub g(@v) { f(@v) }', 'Calling f(Positional)', 'a parameter';
refused 'sub f(Int $x) { }; sub g(*%v) { f(%v) }', 'Calling f(Associative)', 'a slurpy';
refused 'sub f(Int $x) { }; my $b = -> @v { f(@v) }', 'Calling f(Positional)', 'a block parameter';
refused 'sub f(Int $x) { }; class A3 { has @.v; method m { f(@!v) } }', 'Calling f(Positional)', 'an attribute';
refused 'sub f(Int $x) { }; class A2 { has Int %.v; method m { f(%!v) } }', 'Calling f(Associative[Int])', 'a typed attribute';
refused 'sub f(Int $x) { }; my (@v, %w); if 0 { f(%w) }', 'Calling f(Associative)', 'a list declaration';
refused 'sub f(Int $x) { }; my @v[3]; if 0 { f(@v) }', 'Calling f(Positional)', 'a shaped array';
refused 'sub f(Int $x) { }; if 0 { f(my @v) }', 'Calling f(Positional)', 'a declaration in the call';
refused 'sub f(Int $x) { }; my @v; if 0 { f((@v)) }', 'Calling f(Positional)', 'in parentheses';
refused 'sub f(Int $x) { }; my @v; if 0 { f @v }', 'Calling f(Positional)', 'without parentheses';

# families
refused 'multi f(Int $x) { }; multi f(%x) { }; my @v; if 0 { f(@v) }', 'Calling f(Positional)', 'a multi';
refused 'proto f(Int $) {*}; multi f(Int $x) { }; my @v; if 0 { f(@v) }', 'Calling f(Positional)', 'a proto';
refused 'my @v; if 0 { elems(@v, 1) }', 'Calling elems(Positional, Int)';
refused 'my %v; if 0 { pop(%v) }', 'Calling pop(Associative)';

# calls that are left alone
lives-ok { EVAL 'sub f(Int $x) { }; my @v; if 0 { f(@v[0]) }' }, 'an element';
lives-ok { EVAL 'sub f(Int $x) { }; my @v; if 0 { f(|@v) }' }, 'a slip';
lives-ok { EVAL 'sub f(Int $x) { }; my @v; if 0 { f(+@v) }' }, 'a number';
lives-ok { EVAL 'sub f(Int $x) { }; if 0 { f(@*ARGS) }' }, 'a dynamic variable';
lives-ok { EVAL 'sub f(Int $x) { }; my $b = { f(@^v) }' }, 'a placeholder';
lives-ok { EVAL 'sub f(Int $x) { }; constant @v = 1, 2; if 0 { f(@v) }' }, 'a constant';
lives-ok { EVAL 'class A4 { has @.v; method m { f(@.v) } }; sub f(Int $x) { }' }, 'an accessor';
lives-ok { EVAL 'sub f(Int() $x) { }; my @v; if 0 { f(@v) }' }, 'a coercion';
lives-ok { EVAL 'sub f(Str @x) { }; my @v; if 0 { f(@v) }' }, 'an untyped array';

# calls that bind
{
    my @v = 1, 2;
    my %v = a => 1;
    my &v = { 3 };
    sub cool(Cool $x) { $x.^name }
    is cool(@v), 'Array', 'an Array is Cool';
    is cool(%v), 'Hash', 'a Hash is Cool';
    sub list(List $x) { $x.elems }
    is list(@v), 2, 'a List parameter';
    sub map-of(Map $x) { $x.elems }
    is map-of(%v), 1, 'a Map parameter';
    sub code(Code $x) { $x() }
    is code(&v), 3, 'a Code parameter';
    subset Two of List where *.elems == 2;
    sub two(Two $x) { 'two' }
    is two(@v), 'two', 'a subset of List';
    my Int @i = 1, 2;
    sub cools(Cool @x) { @x.elems }
    is cools(@i), 2, 'an element type that is a kind of the wanted one';
    sub typed(Array[Int] $x) { $x.elems }
    is typed(@i), 2, 'Array[Int]';
    my class Own is Array { }
    sub own(Own $x) { $x.elems }
    my @o := Own.new(1, 2, 3);
    is own(@o), 3, 'a class built on Array';
    multi which(@x) { 'array' }
    multi which(%x) { 'hash' }
    multi which(&x) { 'code' }
    is (which(@v), which(%v), which(&v)).join(' '), 'array hash code', 'a multi by sigil';
    my %s is SetHash;
    sub set(SetHash $x) { 'set' }
    is set(%s), 'set', 'a variable of a type';
    sub any(*@x) { @x.elems }
    is any(@v, %v, &v), 4, 'a slurpy';
}
