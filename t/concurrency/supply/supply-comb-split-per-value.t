use v6;
use Test;

# `.comb` and `.split` of a Supply hand on each piece as soon as the text
# shows it, and the elements of `from-list` and the rows of `zip` are items.

plan 44;

sub from(*@texts) { Supply.from-list(@texts) }

is-deeply from("ab1", "2c").comb(/\d+/).list, ("1", "2"), '.comb(regex) matches as each string arrives';
is-deeply from("a1 b", "2 c3").comb(/<alpha> \d/).list, ("a1", "b2", "c3"), '... with what the last match left';
is-deeply from("ab", "cd").comb.list, <a b c d>.List, '.comb';
is-deeply from("ab", "cde").comb(3).list, ("abc", "de"), '.comb(3)';
is-deeply from("ab", "cbcb", "c").comb("bc").list, ("bc", "bc", "bc"), '.comb(string)';
is-deeply from("ab", "cd").comb("").list, <a b c d>.List, '.comb("")';
is-deeply from("ab", "cb").comb("b", 1).list, ("b",), '.comb(string, 1)';
is-deeply from("ab", "cb").comb(/b/, *).list, ("b", "b"), '.comb(regex, *)';
is-deeply from().comb(2).list, (), '.comb of nothing';

is-deeply from("a,b", "c,d").split(",").list, <a bc d>.List, '.split(string)';
is-deeply from("a,b", "c,,d").split(",", :v).list, ("a", ",", "bc", ",", "", ",", "d"), '.split(:v)';
is-deeply from("a,b", "c;d").split(/<[,;]>/, :k).list, ("a", "0", "bc", "0", "d"), '.split(:k)';
is-deeply from("a,b", "c;d").split([",", ";"]).list, <a bc d>.List, '.split(list)';
is-deeply from("ab", "cd").split("").list, ("", "a", "b", "", "c", "d", ""), '.split("")';
is-deeply from("a,b,", "c,d,").split(",", :skip-empty).list, <a bc d>.List, '.split(:skip-empty)';
is-deeply from("a,b", "c,d").split(",", 2).list, <a bc>.List, '.split(string, 2)';
is-deeply from("a,b", "c,d").split(",", 0).list, (), '.split(string, 0)';
is-deeply from("a,", ",b").split(",,").list, <a b>.List, 'a needle across two strings';

sub live(&stage, *@texts) {
    my $source = Supplier.new;
    my @seen;
    stage($source.Supply).tap({ @seen.push($_) }, done => { @seen.push('done') });
    for @texts { $source.emit($_); @seen.push('|') }
    $source.done;
    @seen.join(' ')
}
is live(*.comb(2), "abc", "d"), 'ab | cd | done', 'live .comb(2)';
is live(*.comb, "abc", "d"), 'a b c | d | done', 'live .comb';
is live(*.comb("bc"), "abcb", "c"), 'bc | bc | done', 'live .comb(string)';
is live(*.comb(/\d/), "a1", "2"), '1 | 2 | done', 'live .comb(regex)';
is live(*.split(","), "a,b", "c,"), 'a | bc |  done', 'live .split';
is live(*.split(",", 2), "a,b", "c,d,e"), 'a | bc done |', 'live .split(string, 2)';

{
    my $source = Supplier.new;
    my $combed = $source.Supply.comb(2);
    my (@a, @b);
    $combed.tap({ @a.push($_) });
    $source.emit("abc");
    $combed.tap({ @b.push($_) });
    $source.emit("d");
    $source.emit("e");
    is @a.join(' '), 'ab cd', 'each tap has its own text';
    is @b.join(' '), 'de', '... from when it was made';
}
{
    my $runs = 0;
    my $block = supply { $runs++; emit "a,b"; emit "c,d" };
    my $split = $block.split(",");
    is $runs, 0, 'a supply block does not run before the tap';
    is-deeply $split.list, <a bc d>.List, '.split of a supply block';
}

is Supply.from-list((1, 2), (3, 4)).list.raku, '($(1, 2), $(3, 4))', 'the elements of from-list are items';
is Supply.from-list((1, 2), [3, 4]).map({ .raku }).list.join(' '), '$(1, 2) $[3, 4]', '... in .map';
is Supply.from-list((3, 4), (1, 2)).sort.list.raku, '($(1, 2), $(3, 4))', '... after .sort';
is-deeply Supply.from-list((1, 2), (3, 4)).flat.list, (1, 2, 3, 4), '... and .flat opens them';
is Supply.from-list(1, "a", 2.5).list.raku, '(1, "a", 2.5)', 'a scalar is itself';
{
    my $source = Supplier.new;
    my $got;
    $source.Supply.tap({ $got = .raku });
    $source.emit((1, 2));
    is $got, '(1, 2)', 'a list handed to .emit is no item';
}
my \x = Supply.from-list(1, 2);
my \y = Supply.from-list(3, 4);
is Supply.zip(x, y).list.raku, '($(1, 3), $(2, 4))', 'the rows of zip are items';
is-deeply x.zip(y, :with(&[+])).list, (4, 6), '... those of :with are not made any';
{
    my ($p, $q) = Supplier.new xx 2;
    my @rows;
    $p.Supply.zip-latest($q.Supply).tap({ @rows.push(.raku) });
    $p.emit(1);
    $q.emit(2);
    $p.emit(3);
    is @rows.join(' '), '$(1, 2) $(3, 2)', 'the rows of zip-latest are items';
}
{
    my ($p, $q) = Supplier.new xx 2;
    my @rows;
    $p.Supply.zip($q.Supply).tap({ @rows.push(.raku) });
    $p.emit(1);
    $q.emit(2);
    is @rows.join(' '), '$(1, 2)', 'the rows of a live zip are items';
}

is Supply.from-list(1..3).head("Inf").list, '1 2 3', '.head("Inf")';
is Supply.from-list(1..3).head("2").list, '1 2', '.head("2")';
is Supply.from-list(1..3).head(1.5).list, '1', '.head(1.5)';
is Supply.from-list(1..3).head(-Inf).list, '', '.head(-Inf)';
is Supply.from-list(1..3).tail("2").list, '2 3', '.tail("2")';
{
    my $source = Supplier.new;
    my @seen;
    $source.Supply.map({ $_ }).flat.tap({ @seen.push($_) });
    $source.emit((1, 2));
    $source.emit($(3, 4));
    is @seen, '1 2 3 4', '.flat after .map opens what is emitted';
}
