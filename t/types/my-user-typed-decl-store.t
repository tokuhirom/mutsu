use Test;

# A `my` declaration typed with a user class or role, initialized with a
# value its own type check accepted, stores that value directly
# (ADR-22584 slice 2). These are the behaviours the direct store must keep.

plan 14;

class C { method who { 'C' } }
class D is C { method who { 'D' } }
role R { }
class E does R { }

sub typed-class($x) { my C $z = $x; $z }
sub typed-role($x) { my R $z = $x; $z }

for ^3 {
    is typed-class(D.new).who, 'D', 'subclass instance kept';
}
isa-ok typed-role(E.new), E, 'role doer kept';

throws-like { typed-class(42) }, X::TypeCheck::Assignment,
    'a value of the wrong type is still refused';

# The constraint stays on the variable for later stores.
{
    my C $c = C.new;
    throws-like { $c = 'str' }, X::TypeCheck::Assignment,
        'a later store is still checked';
    $c = Nil;
    ok $c === C, 'Nil resets to the type object';
}

# Definiteness and coercion types keep their own behaviour.
{
    throws-like { my C:D $d = C }, X::TypeCheck::Assignment,
        ':D refuses a type object';
    my Int() $n = '7';
    is-deeply $n, 7, 'a coercion type still coerces';
}

# An Array or Hash value is itemized, as for an untyped `$` declaration.
{
    my Any $a = [1, 2, 3];
    is $a.elems, 3, 'array in a typed scalar';
    my $count = 0;
    $count++ for $a;
    is $count, 1, 'the array is itemized';
}

# A closure sees the stored value.
{
    my C $c = D.new;
    my $get = { $c.who };
    is $get(), 'D', 'closure reads the stored value';
}

# The declaration inside a loop starts fresh each iteration.
{
    my @seen;
    for ^2 -> $i {
        my C $z = $i ?? D.new !! C.new;
        @seen.push: $z.who;
    }
    is-deeply @seen, ['C', 'D'], 'loop declaration per iteration';
}

# The variable's own type is reported.
{
    my C $c = D.new;
    is $c.VAR.of.^name, 'C', '.VAR.of is the declared type';
}
