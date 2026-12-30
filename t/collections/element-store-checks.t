use Test;

# Stores through an element obey the element type and the immutability of the
# container, also those that ++ and a second subscript make.

plan 20;

{
    my Array %h;
    throws-like { %h<n>++ }, X::TypeCheck, '++ on an element of a hash of Arrays';
    throws-like { --%h<n> }, X::TypeCheck, '--';
    throws-like { for %h<n> { $_++ } }, X::TypeCheck, '++ on the topic of a loop';
    throws-like { $_ += 1 for %h<a b> }, X::TypeCheck, '+= on the topic';
    throws-like { %h<a b>»++ }, X::TypeCheck, 'a hyper ++';
    sub step(%q) { %q<n>++ }
    throws-like { step(%h) }, X::TypeCheck, '++ through a parameter';
    is %h.values.grep(Int).elems, 0, 'nothing was stored';
}
{
    my Array @a;
    throws-like { @a[0]++ }, X::TypeCheck, '++ on an element of an array of Arrays';
    is @a.grep(Int).elems, 0, 'nothing was stored';
}
{
    my SetHash %h;
    throws-like { %h<n>++ }, X::TypeCheck, '++ on an element of a hash of SetHashes';
}
{
    my Int %h;
    sub step(%q) { %q<n>++ }
    step(%h);
    is %h<n>, 1, 'a value of the type is stored';
    my %s is SetHash;
    %s<n>++;
    is %s.elems, 1, 'a variable that is a SetHash gets the key';
}
{
    my $s = SetHash.new("a");
    throws-like { $s<a><y> = 1 }, X::AdHoc, message => /'Bool does not support associative'/,
        'a key of a Bool of a SetHash';
    my %b is BagHash = "a", "b";
    throws-like { %b<a><y> = 1 }, X::AdHoc, message => /'Int does not support associative'/,
        'a key of a weight of a BagHash';
    is %b<a>, 1, 'the weight stays';
    %b<a>[0] = 4;
    is %b<a>, 4, 'index 0 of a weight is the weight';
}
{
    my %h := Map.new((a => 1, b => {c => 1}));
    dies-ok { %h{1;2} = 3 }, 'a new key of a Map with two subscripts';
    is %h.elems, 2, 'the Map stays';
    %h{"b";"c"} = 3;
    is %h<b><c>, 3, 'a hash in a Map is written';
}
{
    my %h = a => 1;
    throws-like { $%h[0] := 5 }, X::Bind, 'no bind to index 0 of a hash';
}
