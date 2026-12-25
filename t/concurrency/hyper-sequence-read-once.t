use v6;
use Test;

# A hyper or race sequence has one iterator: a method that uses it leaves
# nothing for the next one, unless the elements were cached (#24283).
plan 67;

sub fresh { (1..3).hyper.map(* + 1) }
sub refused(&read) {
    my $died = False;
    { my $ = read(); CATCH { when X::Seq::Consumed { $died = True } } }
    $died
}

my @iterator =
    Array => *.Array, Seq => *.Seq, eager => *.eager, sum => *.sum, min => *.min,
    max => *.max, sort => *.sort, unique => *.unique, head => *.head, tail => *.tail,
    skip => *.skip, first => *.first, flat => *.flat, Set => *.Set, any => *.any,
    batch => *.batch(2), iterator => *.iterator, race => *.race;
for @iterator -> (:key($name), :value(&read)) {
    my $s = fresh;
    read($s);
    ok refused({ $s.elems }), ".$name uses the iterator";
    my $c = fresh;
    $c.cache;
    ok refused({ read($c) }), ".$name wants the iterator, not the cached elements";
}

my @list =
    list => *.list, List => *.List, elems => *.elems, reverse => *.reverse,
    join => *.join(','), pairs => *.pairs, pick => *.pick;
for @list -> (:key($name), :value(&read)) {
    my $s = fresh;
    read($s);
    ok refused({ $s.elems }), ".$name uses the iterator";
    my $c = fresh;
    $c.cache;
    nok refused({ read($c) }), ".$name takes the cached elements";
}

my @cache = cache => *.cache, gist => *.gist, Str => *.Str, fmt => *.fmt, Numeric => *.Numeric;
for @cache -> (:key($name), :value(&read)) {
    my $s = fresh;
    read($s);
    nok refused({ $s.elems }), ".$name caches the elements";
    $s = fresh;
    $s.elems;
    ok refused({ read($s) }), ".$name after the iterator is gone";
}

{
    my $s = fresh;
    $s.elems;
    is $s.Bool, True, '.Bool reads nothing';
    is $s.is-lazy, False, '.is-lazy reads nothing';
    is $s.^name, 'HyperSeq', '.^name reads nothing';
    throws-like { $s.elems }, X::Seq::Consumed, message => /HyperSeq/, 'the message names the type';
}
{
    my $s = (1..3).race;
    $s.elems;
    throws-like { $s.elems }, X::Seq::Consumed, message => /RaceSeq/, 'and that of a RaceSeq';
}

is any(1, (2, 3).hyper).gist, 'any(1, (2 3))', 'the gist of a junction with a hyper sequence';
is any(1, (2, 3).race.map(* + 1)).gist, 'any(1, (3 4))', 'and with a mapped race sequence';
