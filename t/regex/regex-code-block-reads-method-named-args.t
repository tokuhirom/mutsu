use Test;

# The code block of a regex in a method reads the method's implicit %_, whether
# or not the method reads it elsewhere (#24108).

plan 6;

my @got;
class C {
    method block   { "a" ~~ / a { @got.push: %_<b> } / }
    method assert  { "a" ~~ / a <?{ @got.push: %_<b>; True }> / }
    method stored  { my $r = / a { @got.push: %_<b> } /; "a" ~~ $r }
    method subst   { "a".subst(/ a { @got.push: %_<b> } /, "x") }
    method global  { "aa" ~~ m:g/ a { @got.push: %_<b> } / }
    method s-slash { my $s = "a"; $s ~~ s/ a { @got.push: %_<b> } /x/; $s }
}
C.block(:b(1));   is-deeply @got, [1], 'in a block';
@got = (); C.assert(:b(2));  is-deeply @got, [2], 'in an assertion';
@got = (); C.stored(:b(3));  is-deeply @got, [3], 'in a stored regex';
@got = (); C.subst(:b(4));   is-deeply @got, [4], 'in the pattern of .subst';
@got = (); C.global(:b(5));  is-deeply @got, [5, 5], 'with an adverb';
@got = (); C.s-slash(:b(6)); is-deeply @got, [6], 'in s///';
