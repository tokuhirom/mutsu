use Test;

# A routine that is not `is rw` answers the value of a Scalar, not the Scalar:
# there is nothing to assign to, also where the value is an Array or a Hash.
# An `@` or `%` variable is the container itself.

plan 18;

sub message(&code) {
    CATCH { default { return .message.lines.head } }
    code();
    'accepted'
}

my constant REFUSED = 'Cannot assign to a readonly variable or a value';

{
    my $v = [1, 2];
    sub tail { $v }
    sub returned { return $v }
    is message({ tail() = 9 }), REFUSED, 'an Array in a Scalar';
    is message({ returned() = 9 }), REFUSED, '... from return';
    is message({ returned() ~= 9 }), REFUSED, '... with ~=';
    is $v.raku, '$[1, 2]', 'the Array is as it was';
    tail()[0] = 5;
    tail().push(3);
    is $v.raku, '$[5, 2, 3]', 'its elements can be written';
}

{
    my $v = { a => 1 };
    sub tail { $v }
    is message({ tail() = ('b', 2) }), REFUSED, 'a Hash in a Scalar';
    is $v.raku, '${:a(1)}', 'the Hash is as it was';
}

{
    my @v = [1, 2],;
    sub element { @v[0] }
    is message({ element() = 9 }), REFUSED, 'an Array in an element';
    is @v.raku, '[[1, 2],]', 'the element is as it was';
}

{
    my @v = 1, 2;
    my %v = a => 1;
    sub whole-array { @v }
    sub whole-hash { %v }
    whole-array() = (3, 4);
    is @v.raku, '[3, 4]', 'an array variable is assigned';
    whole-hash() = (b => 2);
    is %v.raku, '{:b(2)}', 'a hash variable is assigned';
}

{
    my $v = [1, 2];
    sub scalar is rw { $v }
    scalar() = 9;
    is $v, 9, 'an is rw routine answers the Scalar';
}

# The items of a List that a routine answers.
{
    sub two-values { (1, 2) }
    is message({ two-values().map({ $_ = 9 }).eager }), 'Cannot assign to an immutable value', '.map over returned values';
    is message({ two-values().grep({ $_ = 9 }).eager }), 'Cannot assign to an immutable value', '.grep over returned values';
    my @a = 1, 2;
    sub slice { @a[0, 1] }
    slice().map({ $_ = 5 }).eager;
    is @a.raku, '[5, 5]', '.map over returned elements';
    my ($x, $y) = 1, 2;
    sub variables { return $x, $y }
    variables().map({ $_ = 5 }).eager;
    is $y, 5, '.map over returned variables';
}

{
    sub one(+x) { x.elems }
    is one(1, 2), 2, 'a sigilless slurpy takes positionals';
    is message({ one(1, :b) }), "Unexpected named argument 'b' passed", '... and no named argument';
}
