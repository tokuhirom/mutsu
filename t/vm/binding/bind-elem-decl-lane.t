use Test;

# `my $x := @a[EXPR]` / `my Str $x := @a[EXPR]` with a computed subscript
# binds the element's own container (#17874). The VM seats that container
# straight into the slot; these pin what the bind means.

plan 14;

{
    my @a = <a b c>;
    my @seen;
    my $i = 0;
    while $i < 6 { my $x := @a[$i % 3]; @seen.push: $x; $i++ }
    is @seen.join, 'abcabc', 'untyped bind reads each element';
}

{
    my @a = <a b c>;
    my $i = 0;
    while $i < 3 { my $x := @a[$i]; $x = $x.uc; $i++ }
    is @a.join, 'ABC', 'assigning through the alias writes the element';
}

{
    my @a = 1, 2, 3;
    my $i = 1;
    my $x := @a[$i];
    @a[1] = 42;
    is $x, 42, 'the alias sees a later store to the element';
}

{
    my @a = <a b c>;
    my @seen;
    my $i = 0;
    while $i < 3 { my Str $x := @a[$i]; @seen.push: $x; $i++ }
    is @seen.join, 'abc', 'Str-typed bind reads each element';
}

{
    my @a = <a b c>;
    my $i = 0;
    while $i < 3 { my Str $x := @a[$i]; $x = $x ~ $x; $i++ }
    is @a.join(','), 'aa,bb,cc', 'assigning through a typed alias writes the element';
}

{
    my @a = 1, <2>, 3;
    my $sum = 0;
    my $i = 0;
    while $i < 3 { my Int $x := @a[$i]; $sum += $x; $i++ }
    is $sum, 6, 'Int-typed bind accepts an allomorph element';
}

{
    my @a = "x", 3;
    my $i = 1;
    throws-like { my Str $x := @a[$i] }, X::TypeCheck::Binding,
        'a mismatching element dies on a typed bind';
}

{
    my @a = "x";
    my $i = 3;
    throws-like { my Str $x := @a[$i] }, X::TypeCheck::Binding,
        'a missing element (Any) dies on a Str-typed bind';
}

{
    my @a = "x";
    my $i = 3;
    my $x := @a[$i];
    $x = "late";
    is @a[3], 'late', 'a missing element autovivifies when assigned through the alias';
}

{
    my %h = a => 1, b => 2;
    my @k = <a b>;
    my $sum = 0;
    for ^2 -> $j { my $x := %h{@k[$j]}; $x *= 10; $sum += $x }
    is $sum, 30, 'computed hash key bind reads the value';
    is %h<a b>.join(','), '10,20', 'and writes through to the hash';
}

{
    my @a = <a b c>;
    my @subs;
    my $i = 0;
    while $i < 3 { my $x := @a[$i]; @subs.push: { $x }; $i++ }
    is @subs.map({ $_() }).join, 'abc', 'a closure captures each bound element';
}

{
    my @a = 1, 2;
    my $i = 0;
    my $x := @a[$i];
    $x++;
    is @a[0], 2, 'increment through the alias';
    ok $x =:= @a[0], 'the alias is the element container';
}
