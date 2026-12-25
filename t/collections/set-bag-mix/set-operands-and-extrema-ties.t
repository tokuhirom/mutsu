use Test;

# Operands read as numbers, and the answer of `max` and `min` for equal values
# (#24117). Every expected value was taken from rakudo.

my $set = set(1, 2);
my $bag = bag(1, 1, 2);
my $mix = (a => 1.5, b => 2).Mix;

subtest 'a Set, Bag or Mix is its total', {
    is -$set, -2, '-set';
    is -$bag, -3, '-bag';
    is -$mix, -3.5, '-mix';
    is +^$set, -3, '+^set';
    is $bag +& 1, 1, 'bag +& 1';
    is $bag +| 4, 7, 'bag +| 4';
    is $set +< 2, 8, 'set +< 2';
    is $set gcd 4, 2, 'set gcd 4';
    is $set div 2, 1, 'set div 2';
    is $set <=> 2, Same, 'set <=> 2';
    is $mix <=> 3.5, Same, 'mix <=> 3.5';
}

subtest 'a string that is no number is refused', {
    my $text = 'ab';
    throws-like { +^$text }, X::Str::Numeric, '+^';
    throws-like { -$text }, X::Str::Numeric, message => /'<HERE>'/, '-';
    throws-like { $text %% 2 }, X::Str::Numeric, '%% on the left';
    throws-like { 2 %% $text }, X::Str::Numeric, '%% on the right';
    throws-like { $text minmax 9 }, X::Str::Numeric, 'minmax';
    ok '4' %% 2, 'a numeric string is a number';
    is +^'4', -5, 'and so for +^';
}

subtest 'max and min of equal values', {
    is (2 max 2e0).raku, '2e0', 'the right one';
    is (2e0 max 2).raku, '2', 'the right one again';
    is (2 min 2e0).raku, '2e0', 'min';
    is ([max] 2, 2e0).raku, '2e0', 'a reduction of two';
    is infix:<max>(2, 2e0).raku, '2e0', 'the routine';
    is (2 Rmax 2e0).raku, '2', 'reversed';
    is ((2, 3) «max» (2e0, 3e0)).raku, '(2e0, 3e0)', 'hyper';
    my $x = 2;
    $x max= 2e0;
    is $x.raku, '2e0', 'max=';
    is (2 max 2.0 max 2e0).raku, '2', 'the first of a chain';
    is ([min] 2, 2e0, 2.0).raku, '2', 'the first of a longer reduction';
    is (2 Zmax 2e0).raku, '(2,).Seq', 'the first for a Z';
    is (2 Xmin 2e0).raku, '(2,).Seq', 'and for an X';
    is (True max 1).raku, 'Bool::True', 'the left one of two Ints';
    is (<2e0> max 2e0).raku, 'NumStr.new(2e0, "2e0")', 'or two Nums';
    is (<2.0> max 2.0).^name, 'Rat', 'but not of two Rats';
    is (2+0i max 2).raku, '2', 'a Complex is compared as a number';
}

subtest 'allomorphs and lists', {
    is <2.0> cmp <2>, More, 'two allomorphs of one number compare as strings';
    is <2.0> cmp 2, Same, 'one beside a number does not';
    is (1, 2) cmp bag(1), Less, 'a list beside a Bag compares with its pairs';
    is ((1 => True),) cmp set(1), Same, 'or a Set';
}

subtest 'a sequence from a Pair', {
    is ({ a => 1 } ... 7).head, (a => 1), 'the seed is read';
    throws-like { ({ a => 1 } ... 7).eager }, X::Method::NotFound, 'a Hash has no next element';
    throws-like { ((a => 1) ... 7).eager }, X::Method::NotFound, 'nor has a Pair';
    throws-like { (set(1) ... 7).eager }, X::Method::NotFound, 'nor a Set';
    is ((a => 1) ... (a => 1)).elems, 1, 'the end is the start';
}

throws-like { my $z = 1+2i; $z minmax 9 }, X::Range::InvalidArg, 'a Complex is no endpoint';

done-testing;
