use Test;
# A Seq nobody else holds gives its elements away; one that is cached or held keeps them.
{
    my @l = <a b c>;
    my $s = @l.map({ $_ => 1 }).cache;
    my %h = $s;
    my %g = $s;
    is %h.keys.sort.join(','), 'a,b,c', 'a hash filled from a cached Seq';
    is-deeply %g, %h, 'the cached Seq still has its elements';
    is $s.elems, 3, 'and can be counted';
}
{
    my $s = <a b>.map({ $_ => [1] });
    my %h = $s;
    %h<a>.push: 2;
    is %h<a>.join(','), '1,2', 'an element of the hash is writable';
    dies-ok { my %g = $s; %g.elems }, 'a held Seq was consumed by the first fill';
}
{
    my %h = 'abcd'.comb.map({ $_ => .ord });
    is %h<d>, 100, 'a map over .comb';
    %h = ("x", "1", "y", "2").Seq;
    is-deeply %h, %(x => '1', y => '2').Hash, 'a flat Seq of keys and values';
}
throws-like { my %h = <a b c>.map({ $_ }) }, X::Hash::Store::OddNumber, 'an odd map';
{
    my @r = (1, 2, 3).map({ my @x = $_, $_ * 2; @x });
    @r[0].push: 9;
    is-deeply @r».elems.List, (3, 2, 2), 'each run of a callback returns its own array';
    is (1, 2, 3).map({ $_ if $_ > 1 }).join(','), '2,3', 'a run without a value adds none';
    is (1..4).grep({ my $x = $_ %% 2; $x }).join(','), '2,4', 'a grep block whose value is a variable';
    is (1..4).first({ my $x = $_ > 2; $x }), 3, 'a first block whose value is a variable';
}
done-testing;
