use Test;

plan 17;

# What `state @a` first holds follows `my @a`.

sub plain-from-shaped {
    my @shaped[2] = 1, 2;
    state @u = @shaped;
    @u.push(9);
    @u;
}
is-deeply plain-from-shaped().List, (1, 2, 9), 'a plain state array takes the elements of a shaped one';
is-deeply plain-from-shaped().List, (1, 2, 9, 9), '... and keeps them on the next call';

sub plain-from-matrix {
    my @matrix[2;2] = (1, 2), (3, 4);
    state @u = @matrix;
    @u;
}
is plain-from-matrix().elems, 4, 'the leaves of a matrix are the elements';
is-deeply (state @in-expression = (my @s[2] = 5, 6)).List, (5, 6), 'in an expression';

sub shaped { state @a[2] = 1, 2; (@a.shape.List, @a[0]) }
is-deeply shaped(), ((2,), 1), 'a declared shape stays, with its elements';

sub native { state int8 @a[2]; @a.List }
is-deeply native(), (0, 0), 'the unset elements of a native shaped array are zeros';
sub typed { state Int @a[2]; @a.List }
is-deeply typed(), (Int, Int), 'those of a typed one are the type object';
sub part { state Int @a[2] = 1,; @a.List }
is-deeply part(), (1, Int), 'the elements a short initializer leaves unset too';
throws-like { sub f { state Int @a[2] = 1, "x"; 1 }; f }, X::TypeCheck, 'a wrong element is refused';
throws-like { sub f { state Int @a[2] = 1, Any; 1 }; f }, X::TypeCheck, 'so is an Any';

sub wrapped { state int8 @a = 1, 300; @a.push(2); @a.List }
is-deeply wrapped(), (1, 44, 2), 'a native element is wrapped to its width';
is-deeply wrapped(), (1, 44, 2, 2), '... once';
sub coerced { state Int(Str) @a = "3", "4"; @a.List }
is-deeply coerced(), (3, 4), 'a coercion type converts the elements';
throws-like { sub f { state Int:D @a = 1, Nil; 1 }; f }, X::TypeCheck, 'a Nil is not a defined element';

# A hash gives its pairs to a shaped array.
my %h = a => 1;
my @pairs[1] = %h;
is-deeply @pairs[0], (a => 1), 'my @a[1] = %h takes the pair';
my $h = %h;
my @item[1] = $h;
is-deeply @item[0], (a => 1), '... also from a scalar';
my @one[1] = ({ a => 1 },);
isa-ok @one[0], Hash, 'a hash in a list is one element';
