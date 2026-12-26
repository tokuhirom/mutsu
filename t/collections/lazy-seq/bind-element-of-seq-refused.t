use Test;

# A Seq, a Range, a number and a string have no element slot that `:=` could
# replace, and the array a Seq was made from stays as it is.

plan 21;

sub refused($description, &code, $message = 'Cannot use bind operator with this left-hand side') {
    try code();
    is-deeply ($!.^name, $!.message), ('X::Bind', $message), $description;
}

{
    my @a = 1, 2;
    refused '.reverse',     { @a.reverse[0] := 5 };
    refused '.Seq',         { @a.Seq[0] := 5 };
    refused '.values',      { @a.values[0] := 5 };
    refused '.keys',        { @a.keys[0] := 5 };
    refused '.sort',        { @a.sort[0] := 5 };
    refused '.map',         { @a.map(* + 1)[0] := 5 };
    refused '.grep',        { @a.grep({ True })[0] := 5 };
    refused 'a slice',      { @a.reverse[0, 1] := 5, 6 };
    my $seq = @a.reverse;
    refused 'in a scalar',  { $seq[0] := 5 };
    my \seq = @a.reverse;
    refused 'sigilless',    { seq[0] := 5 };
    sub reversed { @a.reverse }
    refused 'from a sub',   { reversed()[0] := 5 };
    is-deeply @a, [1, 2], 'the array is unchanged';
}

refused 'Range', { (^3)[0] := 5 };
{
    my $n = 5;
    refused 'a number', { $n[0] := 5 };
    is $n, 5, 'the number is unchanged';
    my $s = 'a';
    refused 'a key of a string', { $s<a> := 5 }, 'Cannot bind to Str';
    my %h = a => 1;
    refused 'a key of a Seq', { %h.pairs<a> := 5 }, 'Cannot bind to Seq';
}

# Below an element of a Seq there are containers again.
{
    my @a = [1, 2], [3];
    @a.reverse[0][0] := 5;
    is-deeply @a, [[1, 2], [5]], 'an element of an array in a Seq is bound';
    my @h = { a => 1 }, { a => 2 };
    @h.reverse[0]<b><c> = 5;
    is-deeply @h, [{ a => 1 }, { a => 2, b => { c => 5 } }], 'a deep store below a Seq';
}

# `.sort` by a routine in a variable: the items when it compares two of them,
# copies when it maps one to its key.
{
    my @a = 1, 2;
    my &compare = { $^a cmp $^b };
    .++ for @a.sort(&compare);
    is-deeply @a, [2, 3], '.sort(&compare) hands out the items';
    my &key = -> $x { -$x };
    .++ for @a.sort(&key);
    is-deeply @a, [2, 3], '.sort(&key) hands out copies';
}
