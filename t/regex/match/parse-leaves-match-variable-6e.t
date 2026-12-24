use v6.e.PREVIEW;
use Test;

# https://github.com/tokuhirom/mutsu/issues/23500
# From 6.e on a parse leaves the caller's $/ alone.

plan 11;

grammar G { token TOP { <a> }; token a { a } }
class Actions { method TOP($/) { make ~$<a> x 2 } }

$/ = 42;
is ~G.parse("a"), "a", '.parse answers the Match';
is $/, 42, '.parse';
{
    my $failed = G.parse("b");
    nok $failed, 'a parse that fails';
    is $/, 42, 'leaves $/ too';
}
G.subparse("ab");
is $/, 42, '.subparse';
is G.parse("a", :actions(Actions)).made, "aa", 'an action reads its own $/';
is $/, 42, 'and the caller keeps its own';

"xy" ~~ /(x)$<n>=(y)/;
G.parse("a");
is "$0$<n>", "xy", 'the captures stay';
nok $<a>, 'and none of the parse is added';

sub routine { "q" ~~ /q/; G.parse("a"); ~$/ }
is routine, "q", 'in a routine';
sub untouched { G.parse("a"); $/.defined }
nok untouched, 'in a routine that matched nothing';
