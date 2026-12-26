use v6;
use Test;

# `/ @(&g) /` calls the wrapper of `&g` only where the regex below it can
# start: rakudo asks the NFA of the interpolated list first.

plan 15;

my @at;
sub at() { my $at = @at.join(","); @at = (); $at }

my regex g { D }
&g.wrap(-> $c { @at.push($c.pos); callsame });

is ("xxxD" ~~ / @(&g) /).Str, "D", "a wrapped regex as the list";
is at(), "3", "... called where it can start";
is ("xDaD" ~~ / a @(&g) /).Str, "aD", "after another atom";
is at(), "3", "... called once";
nok "xxxE" ~~ / @(&g) /, "no match";
is at(), "", "... no call";

is ("xqD" ~~ / @(&g, "q") /).Str, "q", "in a list with a string";
is at(), "", "... not called where the string matches";
my @list = &g, "q";
is ("xxD" ~~ / @list /).Str, "D", "in an array";
is at(), "2", "... called where it can start";

is ("xDDy" ~~ / @(&g)+ /).Str, "DD", "a quantified list";
is at(), "1,2", "... calls it once for each repeat";

is ("xD" ~~ / $(&g) /).Str, "D", 'a scalar interpolation `$(&g)`';
is at(), "0,1", "... calls it at every position";

{
    my regex long { D+ }
    is ("xDDE" ~~ / @(&long, "DDE") /).Str, "DDE", "the longest alternative of a list wins";
}
