use v6;
use Test;

# What a block given to `map`, `grep` or `first` writes: the containers of the
# items it is handed, whichever way the call is spelled.

plan 32;

{
    my @a = 1 .. 4;
    @a.map(-> $x is rw, $y is copy { $x = 0; $y++ }).eager;
    is @a, (0, 2, 0, 4), 'rw beside copy';
    @a.map(-> $x is copy, $y is rw { $x++; $y = $x }).eager;
    is @a, (0, 1, 0, 1), 'copy beside rw';
}
{
    my @a = 1 .. 4;
    throws-like { @a.kv.map(-> $k is rw, $v { }).eager }, X::Parameter::RW, 'a key for an rw parameter';
    throws-like { (1, 2).map(-> $x is rw, $y { }).eager }, X::Parameter::RW, 'a value for an rw parameter';
    throws-like { @a.first(3).map(-> $x is rw { }).eager }, X::Parameter::RW, 'the answer of .first';
    dies-ok { @a.kv.map(-> $k is raw, $v { $k = 5 }).eager }, 'a raw key is a value';
    dies-ok { (1, 2).map(-> $x is raw { $x = 5 }).eager }, 'so is a raw item of a List';
    my @l := (1, 2);
    throws-like { @l.map(-> $x is rw { $x++ }).eager }, X::Parameter::RW, 'a List bound to an array variable';
    is @l, (1, 2), 'which keeps its values';
    @a.kv.map(-> $k is raw, $v is raw { $v = $k }).eager;
    is @a, (0, 1, 2, 3), 'a raw value of .kv';
}
{
    my @a = 1 .. 4;
    map { $_++ }, @a[1 .. 2];
    is @a, (1, 3, 4, 4), 'map over a slice';
    map { $_++ }, @a[1 .. *];
    is @a, (1, 4, 5, 5), 'an open slice';
    my @i = 0, 1;
    map({ $_ = 0 }, @a[@i]);
    is @a, (0, 0, 5, 5), 'an index array';
    map -> $x is rw { $x = 7 }, (@a[2, 3]);
    is @a, (0, 0, 7, 7), 'a slice in parentheses, an rw parameter';
    map { $_++ }, @a[0], @a[1], @a[2];
    is @a, (1, 1, 8, 7), 'several elements';
    is (grep { $_++ }, @a[0, 1]), (2, 2), 'grep answers the elements';
    is @a, (2, 2, 8, 7), 'which it wrote';
    is (first { $_++ }, @a[0, 1]), 3, 'first too';
    is @a, (3, 2, 8, 7), 'and stops there';
    @a[2, 3].flatmap({ $_ = 1 }).eager;
    is @a, (3, 2, 1, 1), '.flatmap over a slice';
    my %h = a => 1, b => 2;
    map { $_++ }, %h<a b>;
    map { $_++ }, %h{*};
    is-deeply %h, { a => 3, b => 4 }, 'slices of a hash';
}
{
    my %h = a => 1, b => 2;
    map { .value++ }, %h;
    is-deeply %h, { a => 2, b => 3 }, 'map over a hash writes its values';
    map -> $p { $p.value = 5 }, %h;
    is-deeply %h, { a => 5, b => 5 }, 'with a parameter';
    my $h = %h;
    map { .value++ }, %$h;
    is-deeply %h, { a => 6, b => 6 }, 'over %$h';
    is (grep { .value++ }, %h).elems, 2, 'grep';
    is-deeply %h, { a => 7, b => 7 }, 'writes them too';
    (first { .key eq 'a' }, %h).value = 1;
    is-deeply %h, { a => 1, b => 7 }, 'the Pair first answers';
    my %i = c => 1;
    is (map { .elems + (.value = 0 if $_ ~~ Pair) }, %h, %i), (2, 1), 'two hashes are two items';
}
{
    my %h = a => 1, b => 2;
    my @p = %h;
    .value++ for @p;
    is-deeply %h, { a => 2, b => 3 }, 'the Pairs of a hash in an array';
    %h<a> = 9;
    is @p.first(*.key eq 'a').value, 9, 'share its containers';
    @p = %h;
    @p.first(*.key eq 'b').value = 0;
    is-deeply %h, { a => 9, b => 0 }, 'after an assignment as well';
    my Int %n = a => 1;
    @p = %n;
    dies-ok { @p[0].value = 'x' }, 'and its value type';
}
