use v6;
use Test;

# What reads a hyper or race sequence without a method call either takes its
# one iterator or caches its elements (#24302).
plan 75;

sub fresh { (1..3).hyper.map(* + 1) }
sub refused(&read) {
    my $died = False;
    { my $ = read(); CATCH { when X::Seq::Consumed { $died = True } } }
    $died
}
sub positional(@a) { @a.elems }
sub single(+@a) { @a.elems }
sub slurpy(*@a) { @a.elems }

my @takes =
    'for'             => -> $s { my $n = 0; $n++ for $s<>; $n },
    'an array store'  => -> $s { my @a = $s<>; @a.elems },
    'a typed store'   => -> $s { my Int @a = $s<>; @a.elems },
    'a hash store'    => -> $s { my %h = (0, |$s); %h.elems },
    '|$s'             => -> $s { (0, |$s).elems },
    '[ ]'             => -> $s { [ $s<> ].elems },
    '[+]'             => -> $s { [+] $s<> },
    'Z'               => -> $s { ($s<> Z (1, 2, 3)).List },
    'X'               => -> $s { ($s<> X (1, 2)).List },
    'eqv'             => -> $s { $s<> eqv (2, 3, 4).hyper },
    '(|)'             => -> $s { $s<> (|) (1, 2) },
    '(elem)'          => -> $s { 2 (elem) $s<> },
    '>>.'             => -> $s { $s<>>>.succ },
    '+@a'             => -> $s { single($s<>) },
    'append'          => -> $s { my @a; @a.append: $s<>; @a.elems },
    'sum'             => -> $s { sum($s<>) },
    'first'           => -> $s { first(2, $s<>) },
    'classify'        => -> $s { classify({ $_ }, $s<>) },
    'zip'             => -> $s { zip($s<>, (1, 2, 3)).List };
for @takes -> (:key($name), :value(&read)) {
    my $s = fresh;
    read($s);
    ok refused({ $s.elems }), "$name takes the iterator";
    ok refused({ read($s) }), "$name needs one";
}

my @caches =
    '~'               => -> $s { ~$s },
    'a string'        => -> $s { "$s" },
    '+'               => -> $s { +$s },
    '=='              => -> $s { $s == 3 },
    '[0]'             => -> $s { $s[0] },
    '>>+>>'           => -> $s { ($s<> >>+>> 1).List },
    '@a'              => -> $s { positional($s) },
    '*@a'             => -> $s { slurpy($s<>) },
    'join'            => -> $s { join(',', $s<>) },
    'sort'            => -> $s { sort($s<>).List },
    'reverse'         => -> $s { reverse($s<>).List };
for @caches -> (:key($name), :value(&read)) {
    my $s = fresh;
    read($s);
    nok refused({ $s.elems }), "$name caches the elements";
    $s = fresh;
    $s.elems;
    ok refused({ read($s) }), "$name after the iterator is gone";
}

{
    my $s = fresh;
    $s.elems;
    is ?$s, True, 'truth reads nothing';
    is-deeply $s eqv $s, True, 'a sequence is eqv itself, consumed or not';
    my $n = 0;
    $n++ for $s;
    is $n, 1, 'one item of a `for`';
    my @a;
    @a.push: $s;
    is @a.elems, 1, 'one item of a push';
}
{
    my @a = fresh;
    is-deeply @a, [2, 3, 4], 'a call fills an array';
    my $s = fresh;
    my @b = $s;
    is @b.elems, 1, 'a sequence in a `$` is one element of it';
    is-deeply (1, 2).hyper eqv (1, 2).Seq, False, 'a HyperSeq is not eqv a Seq';
}

# Neither class is Cool.
for <words chars uc Rat abs comb trim> -> $name {
    throws-like { fresh()."$name"() }, X::Method::NotFound, ".$name is no method of it",
        message => /HyperSeq/;
}
{
    my $s = (1, 2).race;
    $s.elems;
    throws-like { my @a = $s<> }, X::Seq::Consumed, 'the message of a RaceSeq', message => /RaceSeq/;
}
