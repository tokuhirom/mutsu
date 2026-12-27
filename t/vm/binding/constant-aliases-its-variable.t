use Test;

# A constant binds what its initializer answers: a variable is aliased (#24990).
# A named variable of an inner block is another one per entry, so those rows
# are at the unit's own level.

plan 24;

constant C = my $x = 5;
$x = 7;
is C, 7, 'a constant follows the variable it was initialized with';
C = 9;
is $x, 9, '... and an assignment to it goes to that variable';
C++;
is $x, 10, '... as does a step';

{
    constant $c = $ = 5;
    is $c.VAR.^name, 'Scalar', 'a constant holds the container of an anonymous scalar';
    $c = 6;
    is $c, 6, '... which it can assign';
}

{
    my constant B = $ = True;
    B = False;
    is B, False, 'so does a `my constant`';
}

constant @c = my @x = 5, 6;
@x[0] = 7;
is-deeply @c, [7, 6], 'an array constant is the array it was initialized with';
@c.push: 8;
is @x.elems, 3, '... both ways';

constant %h = my %x = a => 1;
%x<b> = 2;
is %h.elems, 2, 'a hash constant is the hash it was initialized with';

my @y;
BEGIN @y = 5, 6;
constant @d = @y;
@y[0] = 9;
is-deeply @d, [9, 6], 'an array constant aliases a variable declared before it';

{
    constant D = 5;
    throws-like { D = 6 }, X::Assignment::RO, 'a constant that holds a value is not assignable';
    constant $d = 5;
    dies-ok { $d = 6 }, '... with a sigil neither';
    is $d, 5, '... and keeps its value';
    constant L = [1, 2];
    L[0] = 3;
    is-deeply L, [3, 2], 'the elements of an array in a constant are assignable';
}

{
    sub scalar { constant C = my $ = 0; C++; C }
    scalar;
    is scalar, 2, 'the variable of a constant in a routine is made once';
    sub hash($k) { constant %seen = my %; %seen{$k}++; %seen.elems }
    hash 1;
    is hash(2), 2, '... a hash too';
    my $last;
    for 1..3 { constant C = my $ = 0; C += $_; $last = C }
    is $last, 6, '... and the one of a loop body';
    sub item { constant @c = my $ = 5; @c }
    is item, (5,), 'an array constant of a scalar holds its value';
}

{
    class Counter {
        constant Count = my $ = 0;
        constant %by-name = my %;
        method step($name) { %by-name{$name}++; ++Count }
        method names { %by-name.keys.sort }
    }
    Counter.step('a');
    is Counter.step('b'), 2, 'a method steps a constant of its class';
    is Counter::Count, 2, '... and the package symbol is the same container';
    is-deeply Counter.names, <a b>.Seq, '... a hash constant is one hash';
}

{
    module M {
        constant Shared is export = my $inner = 5;
        our sub inner { $inner }
    }
    import M;
    Shared++;
    is M::inner(), 6, 'an exported constant is the variable of its module';
}

throws-like 'constant C = my $x = 1; constant C = my $y = 2;', X::Redeclaration,
    'a second constant of the name is still a redeclaration';
throws-like 'constant C = my $x = die "no";', X::Comp::BeginTime,
    'a failing initializer is still a failure of the compilation';
