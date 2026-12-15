use Test;

# A closure's `$x = ...` to a captured outer scalar writes through the cell
# the closure captured (ADR-18244 stage B, #18274). Every store below must
# behave exactly as the by-name store did.

plan 16;

# Reader and writer closures made by one call share the variable.
sub make-pair {
    my $state = 0;
    my &r = -> $x { $state };
    my &w = -> $x { $state = $x };
    (&r, &w)
}
my ($r, $w) = make-pair();
$w(5);
is $r(0), 5, 'a sibling closure sees the store';
is $w(7), 7, 'the assignment returns the new value';
is $r(0), 7, 'a second store is seen too';

# Each call of the factory has its own variable.
my ($r2, $w2) = make-pair();
$w2(42);
is $r(0), 7, 'another activation keeps its own variable';
is $r2(0), 42, 'the new activation got the store';

# The creator sees the closure's store.
{
    my $count = 0;
    my &bump = { $count = $count + 1 };
    bump() for ^3;
    is $count, 3, 'the declaring scope sees each store';
}

# A typed outer variable still checks its constraint.
{
    my Int $t = 1;
    my &set = -> $v { $t = $v };
    set(3);
    is $t, 3, 'an allowed value is stored';
    throws-like { set('x') }, X::TypeCheck::Assignment, 'a wrong type still dies';
    is $t, 3, 'the failed store left the value alone';
}

# Nil resets to the default, `is default` included.
{
    my $d is default(17) = 1;
    my &clear = { $d = Nil };
    clear();
    is $d, 17, 'Nil assigns the is default value';
    my $plain = 5;
    my &nil-it = { $plain = Nil };
    nil-it();
    nok $plain.defined, 'Nil assigns the type object';
}

# An aggregate is itemized as by `=`.
{
    my $item;
    my &put = { $item = (1, 2, 3) };
    put();
    is $item.elems, 3, 'a list is stored';
    is-deeply $item, (1, 2, 3), 'the list is stored as one item';
}

# The store reaches a closure made in a loop body over the outer variable.
{
    my $last = '';
    my @setters = (^3).map: -> $i { -> { $last = "s$i" } };
    @setters[1]();
    is $last, 's1', 'a closure made per iteration stores into the shared variable';
}

# A readonly outer binding still refuses the store.
{
    sub ro($p) { my &f = { $p = 1 }; f() }
    throws-like { ro(5) }, Exception, message => /readonly/, 'a readonly parameter refuses the store';
}

# A closure that escapes and is called after its creator returned.
{
    sub counter { my $n = 0; -> { $n = $n + 1 } }
    my &c = counter();
    c() for ^4;
    is c(), 5, 'an escaped closure keeps updating its variable';
}
