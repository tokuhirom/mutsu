use Test;

plan 7;

class BaseActions { has $.prefix }
class Actions is BaseActions {
    method ordinary($/) { make 'ordinary' }
}

grammar Words {
    token TOP { <word> <.hidden> <ordinary> }
    token word { 'a' }
    token hidden { 'b' }
    token ordinary { 'c' }
}

my @probed;
my @called;
BaseActions.^add_fallback(
    -> $, $name { @probed.push($name); $name eq 'word' || $name eq 'hidden' },
    method ($name) {
        -> \self, $/ {
            @called.push($name);
            make self.prefix ~ $/.Str;
        }
    },
);

my $match = Words.parse('abc', :actions(Actions.new(:prefix<matched:>)));
is $match<word>.made, 'matched:a', 'an inherited MOP fallback can make a value';
is $match<ordinary>.made, 'ordinary', 'declared actions take precedence';
nok $match<hidden>:exists, 'a silent rule stays out of the captures';
is-deeply @called.Array, ['word', 'hidden'], 'each fallback action fires once';
is-deeply @probed.Array, ['word', 'hidden', 'TOP'], 'missing TOP declines once';

grammar Manual {
    token TOP { <piece> }
    method piece { /a/(self)."!reduce"("piece") }
}

@probed = ();
ok Manual.parse('a', :actions(Actions.new)), 'a declined manual reduction still matches';
is-deeply @probed.Array, ['piece', 'TOP'], 'manual reduction probes the fallback once';
