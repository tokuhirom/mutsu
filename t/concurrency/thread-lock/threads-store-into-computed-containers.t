use Test;
plan 5;

# Element stores of several threads into a container that an expression
# answers, or into an object hash that is an element of another hash, all
# arrive (#26033). (Rakudo itself loses or crashes on such stores.)

sub stored(&store) {
    await (^6).map: -> $t { start { store($t, $_) for ^200; 1 } }
}

{
    my %inner{Str};
    my %outer = k => %inner;
    stored -> $t, $i { %outer<k>{"$t-$i"} = $i };
    is %outer<k>.elems, 1200, 'an object hash inside a hash';
}

{
    my Int %inner{Str};
    my %outer = k => %inner;
    stored -> $t, $i { %outer<k>{"$t-$i"} = $i };
    is %outer<k>.elems, 1200, 'a typed object hash inside a hash';
}

{
    my %h;
    my $ref = %h;
    sub answer { $ref }
    stored -> $t, $i { answer(){"$t-$i"} = $i };
    is %h.elems, 1200, 'the hash a sub answers';
}

{
    my Int %h{Str};
    my $ref = %h;
    sub answer { $ref }
    stored -> $t, $i { answer(){"$t-$i"} = $i };
    is %h.elems, 1200, 'the object hash a sub answers';
}

{
    my @a;
    my $ref = @a;
    sub answer { $ref }
    stored -> $t, $i { answer()[$t * 200 + $i] = $i };
    is @a.grep(*.defined).elems, 1200, 'the array a sub answers';
}
