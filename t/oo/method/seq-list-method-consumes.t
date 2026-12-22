use Test;

# A method Rakudo defines through `self.list` or `self.iterator` takes the
# iterator of a Seq, so a second read dies with X::Seq::Consumed (#23064).

plan 62;

sub state-of($s) { (try { $s.elems.Str }) // $!.^name }

# Name => arguments.
my @consumes =
    any => \(), all => \(), one => \(), none => \(),
    tree => \(), tree => \(1), tree => \(*),
    toggle => \(* < 9), rotate => \(), rotate => \(1), are => \(), are => \(Int),
    slice => \(0, 1), minpairs => \(), maxpairs => \(), collate => \(), chrs => \(),
    Supply => \(), Capture => \(), flatmap => \({ $_ }), deepmap => \(* + 1),
    duckmap => \(-> Int $x { $x }), nodemap => \(* + 1);

for @consumes -> (:key($name), :value($args)) {
    my $s = (1..4).map(* + 0);
    my $r = $s."$name"(|$args);
    is state-of($s), 'X::Seq::Consumed', "$name with {$args.elems} arguments consumes a map";
    my $g = gather { take 1; take 2 };
    $r = $g."$name"(|$args);
    is state-of($g), 'X::Seq::Consumed', "... and a gather";
}

for <Hash hash invert pairup> -> $name {
    my $s = (a => 1, b => 2).Seq;
    my $r = $s."$name"();
    is state-of($s), 'X::Seq::Consumed', "$name consumes a Seq of pairs";
}

{
    my $s = (1..3).map(* + 0);
    is $s.any.raku, 'any(1, 2, 3)', '.any answers the junction';
    throws-like { $s.all }, X::Seq::Consumed, 'a second junction method dies';
}
{
    my $s = (1..3).map(* + 0);
    $s.cache;
    is $s.any.raku, 'any(1, 2, 3)', '.any of a cached Seq';
    is $s.elems, 3, '... leaves it readable';
}
{
    my $s = (1..3).map(* + 0);
    my $j = any($s<>);
    is $s.elems, 3, 'the listop `any` reads through the cache';
}

# `.tree(&closure)` hands the list itself to the closure.
{
    my $s = (1..4).map(* + 0);
    is $s.tree(*.elems), 4, '.tree(*.elems) of a Seq';
    is $s.elems, 4, '... leaves it readable';
    $s = (1..4).map(* + 0);
    is $s.tree(*.join('|')), '1|2|3|4', '.tree(*.join) of a Seq';
    is state-of($s), 'X::Seq::Consumed', '... consumes it';
}
is (1..3).tree(*.join('|'), * + 1), '1|2|3', '.tree(&a, &b) of a Range';
is ((1, 2).Seq, (3, 4)).tree(*.join('|'), *.join('-')), '1-2|3-4', '... of a Seq in a List';
is ((1, 2), (3, 4)).tree([*.join('|'), *.join('-')]), '1-2|3-4', '.tree([&a, &b])';
