use Test;

# A `Seq.new($iterator)` that nothing has read yet holds its elements for
# operators, core routines and subscripts, as any other Seq does (#25057).

plan 12;

sub two { Seq.new((1, 2).iterator) }

subtest 'operators' => {
    plan 9;
    is two() + 1, 3, 'infix:<+> counts the elements';
    ok two() == 2, 'infix:<==>';
    is two() ~ 'x', '1 2x', 'infix:<~>';
    is (two() x 2), '1 21 2', 'infix:<x>';
    is-deeply (two() ... 5).List, (1, 2, 3, 4, 5), 'the start of a sequence';
    is-deeply (1 ... Seq.new((3,).iterator)).List, (1, 2, 3), 'the end of a sequence';
    is-deeply two() eqv 3, False, 'infix:<eqv> with a scalar';
    is-deeply two() eqv two(), True, 'infix:<eqv> with a Seq';
    is-deeply ?Seq.new(().iterator), False, 'an empty one is false';
}

subtest 'core routines' => {
    plan 12;
    is-deeply sort(Seq.new((3, 1, 2).iterator)).List, (1, 2, 3), 'sort';
    is-deeply set(two()), set(1, 2), 'set';
    is abs(two()), 2, 'abs';
    is-deeply pairs(two()).List, (0 => 1, 1 => 2), 'pairs';
    is-deeply kv(two()).List, (0, 1, 1, 2), 'kv';
    is-deeply keys(two()).List, (0, 1), 'keys';
    is-deeply antipairs(two()).List, (1 => 0, 2 => 1), 'antipairs';
    is-deeply unique(Seq.new((3, 3, 4).iterator)).List, (3, 4), 'unique';
    is-deeply squish(Seq.new((3, 3, 4).iterator), :as(* % 3)).List, (3, 4), 'squish(:as)';
    is-deeply produce(&[+], two()).List, (1, 3), 'produce';
    is-deeply head(1, two()).List, (1,), 'head';
    is-deeply skip(1, two()).List, (2,), 'skip';
}

subtest 'subscripts' => {
    plan 4;
    is-deeply two()[*]:kv, (0, 1, 1, 2), '[*]:kv';
    is-deeply two()[0, 1]:p, (0 => 1, 1 => 2), '[0, 1]:p';
    is-deeply two()[1]:exists, True, '[1]:exists';
    is-deeply two()[*-1], 2, '[*-1]';
}

subtest 'bound to a positional parameter' => {
    plan 3;
    sub elems-of(@a) { @a.elems, @a.elems }
    is-deeply elems-of(two()), (2, 2), '.elems, twice';
    is-deeply elems-of((1, 2, 1).squish(:as({ $_ }))), (3, 3), '.elems of a squish(:as)';
    my @a := two().cache;
    is @a.elems, 2, '.elems of a cached one';
}

subtest 'the count after a read' => {
    plan 3;
    my $str = two();
    $str.Str;
    is $str.Numeric, 2, '.Numeric after .Str';
    my $gist = two();
    $gist.gist;
    is $gist.Numeric, 2, '.Numeric after .gist';
    is +two(), 2, 'prefix:<+>';
}

subtest '.pairup' => {
    plan 2;
    is-deeply Seq.new((1, 2, 3, 4).iterator).pairup.List, (1 => 2, 3 => 4), 'an even count';
    throws-like { Seq.new((1, 2, 3).iterator).pairup.List }, Exception,
        message => /'Odd number of elements'/, 'an odd count';
}

subtest 'in a list' => {
    plan 3;
    is [two(), 3].Str, '1 2 3', '.Str of an Array around one';
    is "{(two(), 3)}", '1 2 3', 'interpolation of a List around one';
    is-deeply List.new(two()).elems, 1, 'List.new stores it as one element';
}

subtest 'an argument among several of Array.new stays whole' => {
    plan 5;
    is Array.new((1, 2).map(* + 1), 3).elems, 2, 'a .map';
    is Array.new((1, 2).Seq, 3).elems, 2, 'a Seq';
    is Array.new(1..2, 3).elems, 2, 'a Range';
    is-deeply Array.new(1..2), [1, 2], 'one Range alone is its elements';
    is-deeply Array.new(two()), [1, 2], 'one Seq alone is its elements';
}

subtest 'a filter that answers no Bool' => {
    plan 3;
    is-deeply (1, 2, 3).grep(* + 1).List, (1, 2, 3), '.grep(* + 1)';
    is-deeply (0, 1, 2).grep(* +& 1).List, (1,), '.grep(* +& 1)';
    is-deeply two().grep(* > 1, :k).List, (1,), '.grep(:k) of an unread Seq';
}

# An iterator that never ends is read only as far as the result is.
class Endless does Iterator {
    has $.pulled = 0;
    method pull-one { die 'pulled too far' if $!pulled > 200; ++$!pulled }
}
sub endless { Seq.new(Endless.new) }

subtest 'an endless iterator' => {
    plan 11;
    is-deeply head(2, endless()).List, (1, 2), 'head';
    is-deeply skip(2, endless()).head, 3, 'skip';
    is-deeply pairs(endless()).head(2).List, (0 => 1, 1 => 2), 'pairs';
    is-deeply kv(endless()).head(4).List, (0, 1, 1, 2), 'kv';
    is-deeply values(endless()).head(2).List, (1, 2), 'values';
    is-deeply unique(endless()).head(2).List, (1, 2), 'unique';
    is-deeply squish(endless()).head(2).List, (1, 2), 'squish';
    is-deeply produce(&[+], endless()).head(3).List, (1, 3, 6), 'produce';
    is-deeply cache(endless())[1], 2, 'cache';
    is-deeply endless().pairup.head(2).List, (1 => 2, 3 => 4), '.pairup';
    is-deeply endless() eqv 'a', False, 'eqv with a scalar reads nothing';
}

subtest 'an endless gather' => {
    plan 5;
    sub counting() { gather { my $i = 0; loop { die 'too far' if $i > 200; take ++$i } } }
    is-deeply head(2, counting()).List, (1, 2), 'head';
    is-deeply pairs(counting()).head(2).List, (0 => 1, 1 => 2), 'pairs';
    is-deeply kv(counting()).head(4).List, (0, 1, 1, 2), 'kv';
    is-deeply unique(counting()).head(2).List, (1, 2), 'unique';
    is-deeply produce(&[+], counting()).head(3).List, (1, 3, 6), 'produce';
}

subtest 'a routine that reads the Seq spends it' => {
    plan 3;
    for <unique keys pairs> -> $name {
        my $s = two();
        &::($name)($s).elems;
        throws-like { $s.List }, X::Seq::Consumed, $name;
    }
}
