use Test;

# A SetHash, BagHash or MixHash is one object: every holder reads a weight
# written through any of them, and `.WHICH` survives the write (#23278).

plan 29;

for (BagHash, 2, 5), (MixHash, 2, 2.5), (SetHash, True, False) -> ($type, $old, $new) {
    my $name = $type.^name;
    my $b = <a a>."$name"();
    my $c = $b;
    my $which = $b.WHICH;
    is $c<a>, $old, "$name starts at $old";
    for $b.values { $_ = $new }
    is $c<a>, $new, "$name: a .values write reaches the other holder";
    for $b.pairs { .value = $old }
    $b<z> = 1;
    is $c<z>, $b<z>, "$name: a new key does";
    is $b.WHICH, $which, "$name: .WHICH survives";
    ok $which.^name eq 'ObjAt' && $which.Str.starts-with("$name|"), "$name: .WHICH is an ObjAt of the type";
    ok $b === $c && $b !=== <a a>."$name"(), "$name: === compares the object";
    ok $b."$name"() === $b, "$name: .$name is the object itself";
}
{
    my $b = <a a>.BagHash;
    my $c = $b;
    for $b.kv -> $, $v is rw { $v = 7 }
    is $c<a>, 7, 'a .kv write reaches the other holder';
    my $pair = $b.pairs[0];
    $pair.value = 3;
    is $c<a>, 3, 'and one through a Pair kept from .pairs';
}
{
    my $b = <a a>.BagHash;
    my @a = $b,;
    @a[0]<a> = 7;
    @a[0]<n>++;
    is-deeply $b, (a => 7, n => 1).BagHash, 'a store through an array element';
}
{
    my $b = <a a>.BagHash;
    my %seen{Mu};
    %seen{$b} = 1;
    my $set = set($b,);
    $b<a> = 5;
    ok %seen{$b} && $b (elem) $set, 'is still the same key after a store';
}
ok bag(<a a>) === bag(<a a>), 'an immutable Bag is identified by its elements';
{
    my $b = <a a>.BagHash;
    my $deep = { list => [$b,] };
    $deep<list>[0]<a> = 4;
    is $b<a>, 4, 'a store through three subscripts';
    $deep<list>[0]<a>++;
    is $b<a>, 5, 'and a step';
    ok BagHash($b) === $b, 'BagHash($b) is the object itself';
}
