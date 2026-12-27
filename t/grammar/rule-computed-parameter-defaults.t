use Test;

# https://github.com/tokuhirom/mutsu/issues/24896
# The default of a rule's parameter runs once for each call that omits the
# argument, and what it writes stays written.

plan 23;

{
    my $n = 0;
    grammar Sub { token TOP { <t> <t> }; token t($x = $n++) { a { make $x } } }
    is-deeply Sub.parse('aa')<t>».made, [0, 1], 'a subrule: one value for each call';
    is $n, 2, '... and one evaluation';
}
{
    my $n = 0;
    grammar Named { token TOP { <t> <t(:x(7))> <t> }; token t(:$x = $n++) { a { make $x } } }
    is-deeply Named.parse('aaa')<t>».made, [0, 7, 1], 'a named parameter';
    is $n, 2, '... evaluated only when it is left out';
}
{
    my @l;
    grammar Start { token TOP($x = @l.push(1).elems) { a { make $x } } }
    is Start.parse('a').made, 1, 'a start rule';
    is @l.elems, 1, '... evaluates its default once';
    is Start.parse('a', :args(\(5))).made, 5, 'a start rule with an argument';
    is @l.elems, 1, '... does not evaluate it';
}
{
    my $n = 0;
    grammar Dynamic {
        token TOP { <t> }
        token t($*x = ++$n) { a <u> }
        token u { b { make $*x } }
    }
    is Dynamic.parse('ab')<t><u>.made, 1, 'a dynamic parameter';
    is $n, 1, '... is evaluated once';
}
{
    my $n = 0;
    grammar Earlier {
        token TOP { <t(5)> <t(6)> }
        token t($x, $y = $x + $n++, :$z = $y * 2) { a { make ($x, $y, $z) } }
    }
    is-deeply Earlier.parse('aa')<t>».made, [(5, 5, 10), (6, 7, 14)],
        'a default reads the parameters before it';
}
{
    my $n = 0;
    grammar Again { token TOP { [ <t> b || <t> c ] }; token t($x = $n++) { a { make $x } } }
    is Again.parse('ac')<t>.made, 1, 'the call of a second alternative evaluates it again';
}
{
    my $n = 0;
    my token t($x = $n++) { a { make $x } }
    is-deeply ('aa' ~~ /<t> <t>/)<t>».made, [0, 1], 'a lexical token';
    is $n, 2, '... writes the variable';
    my regex r($x = $n++) { a { make $x } }
    is ('a' ~~ /<x=&r>/)<x>.made, 2, 'a regex called through its variable';
}
{
    class R { has $.v }
    grammar Object { token TOP { <t> }; token t($x = R.new(v => 3)) { a { make $x.v } } }
    is Object.parse('a')<t>.made, 3, 'a default that is an object';
    grammar Self {
        token TOP { <t> }
        token t($x = self.foo) { a { make $x } }
        method foo { 8 }
    }
    is Self.parse('a')<t>.made, 8, 'a default that calls a method of the grammar';
    grammar PairValue { token TOP { <t> <t((b => 2))> }; token t($x = (a => 1)) { a { make $x } } }
    is-deeply PairValue.parse('aa')<t>».made, [(a => 1), (b => 2)], 'a Pair';
    grammar Words { token TOP { <t> }; token t(@x = <a b>) { @x { make @x.elems } } }
    is Words.parse('a')<t>.made, 2, 'an array parameter';
}
{
    grammar Copy {
        token TOP { <t> <t(5)> <u> }
        token t($x is copy = 2) { a { $x++; make $x } }
        token u($x is copy = 1 + 1) { a { $x++; make $x } }
    }
    my $m = Copy.parse('aaa');
    is-deeply $m<t>».made, [3, 6], 'the code of a rule writes an `is copy` parameter';
    is $m<u>.made, 3, '... with a computed default too';
    my $v = 2;
    grammar CopyVar { token TOP { <t($v)> }; token t($x is copy) { [ a { $x++ } ]+ { make $x } } }
    is CopyVar.parse('aaa')<t>.made, 5, '... at each step';
    is $v, 2, '... and not the variable passed';
}
