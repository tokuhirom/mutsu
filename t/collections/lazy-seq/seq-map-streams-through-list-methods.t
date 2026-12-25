use Test;

# A list method on a `.map` or `.grep` nothing has read yet does not run the
# block at the call: the block runs as the result is read (#24307).

plan 68;

my $runs;
sub source { $runs = 0; (1..5).map({ $runs++; $_ }) }

my %calls =
    'flat'      => { $_.flat },
    'lazy'      => { $_.lazy },
    'batch'     => { $_.batch(2) },
    'rotor'     => { $_.rotor(2) },
    'unique'    => { $_.unique },
    'squish'    => { $_.squish },
    'repeated'  => { $_.repeated },
    'produce'   => { $_.produce(&[+]) },
    'kv'        => { $_.kv },
    'pairs'     => { $_.pairs },
    'antipairs' => { $_.antipairs };

my %first =
    'flat' => 1, 'lazy' => 1, 'batch' => (1, 2), 'rotor' => (1, 2), 'unique' => 1,
    'squish' => 1, 'produce' => 1, 'kv' => 0, 'pairs' => (0 => 1),
    'antipairs' => (1 => 0);

for %calls.sort {
    my $name = .key;
    my $result = .value.(source);
    # Rakudo's .produce reads the first element at the call.
    ok $runs <= ($name eq 'produce' ?? 1 !! 0), ".$name does not run the block";
    next if $name eq 'repeated';
    is-deeply $result.head, %first{$name}, ".$name: the first element";
    ok $runs < 5, ".$name: reading one element does not run the block to the end";
}

{
    my @log;
    (1..3).map({ @log.push("make $_"); $_ }).unique.map({ @log.push("use $_") }).sink;
    is @log.join(', '), 'make 1, use 1, make 2, use 2, make 3, use 3',
        'the blocks before and after .unique take turns';
}
{
    my @log;
    for <a b c>.map({ @log.push("make $_"); $_ }).kv -> $i, $v {
        @log.push("use $v");
        last if $i == 1;
    }
    is @log.join(', '), 'make a, use a, make b, use b', 'last stops the block behind .kv';
}
{
    my $result = (1..4).map({ die 'three' if $_ == 3; $_ }).unique;
    is $result.head(2), (1, 2), 'what comes before the failing element is there';
    my $again = (1..4).map({ die 'three' if $_ == 3; $_ }).unique;
    throws-like { $again.eager }, X::AdHoc, message => 'three', 'the block dies when it is read';
}

# The result is a Seq like any other.
for <flat batch rotor unique kv pairs> -> $name {
    my $seq = %calls{$name}(source);
    is $seq.^name, 'Seq', ".$name answers a Seq";
    nok $seq.is-lazy, ".$name of a finite list is not lazy";
    $seq.List;
    throws-like { $seq.List }, X::Seq::Consumed, ".$name can be read once";
}
{
    my $source = source;
    my $unique = $source.unique;
    throws-like { $source.List }, X::Seq::Consumed, 'the call consumes the source';
    is $unique.elems, 5, 'the result has every element';
}
{
    my $source = source.cache;
    is $source.unique.elems, 5, 'a cached source is read';
    is $source.elems, 5, 'and stays readable';
}
is-deeply (source.kv, 9).List.raku, '((0, 1, 1, 2, 2, 3, 3, 4, 4, 5).Seq, 9)', 'as an element of a list';
my %h = <a b>.map(*.uc).antipairs;
is-deeply %h, {A => 0, B => 1}, 'a hash made from .antipairs';
my @a = source.batch(2);
is @a.elems, 3, 'an array made from .batch';

# A block that only computes shows nothing of when it runs, and may run at once.
is-deeply <b a b>.map(*.uc).unique.List, <B A>, 'a method call on the element';
is-deeply (1..6).grep(* %% 2).kv.List, (0, 2, 1, 4, 2, 6), 'a grep';
is-deeply <x1 y x2>.grep(/^x/).map({ .chars, 1 }).flat.List, (2, 1, 2, 1), 'a chain';

# The same call reaches a method the program declares, which may do anything.
{
    my @log;
    class Loud { has $.n; method uc { @log.push("uc $!n"); $!n } }
    my $result = (1..3).map({ Loud.new(n => $_) }).List.map(*.uc).unique;
    is @log.elems, 0, 'a user method named like a built-in one does not run at the call';
    $result.head;
    is @log.join(', '), 'uc 1', 'and runs for the element that is read';
}

# A reader that needs every element runs the block.
{
    my @two = 1, 2;
    ok (3, 4).map({ $runs++; $_ }).unique == @two, '== compares the number of elements';
    is (3, 4).map({ $runs++; $_ }).unique cmp (3, 4), Order::Same, 'cmp compares the elements';
    is (1..3).map({ $_, start { $_ } }).flat.elems, 6, '.flat over lists with objects in them';
}
