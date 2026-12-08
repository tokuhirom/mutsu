use Test;

# A routine owns its `$/`: a caller's `$/` parameter (readonly) must not make
# the callee's smartmatches keep their first result (#20431).

plan 7;

sub f(Str $i) { $i ~~ /^ \w/; $i ~~ /^ \w+/; ~$/ }
sub with-slash-param($/) { f("IJ") }
sub plain-param($x) { f("IJ") }
is with-slash-param(1), 'IJ', 'second match updates $/ under a caller $/ parameter';
is plain-param(1), 'IJ', 'second match updates $/ under a plain caller';

sub g(Str $i) { $i ~~ /^ \w/; my $first = ~$/; $i ~~ /^ \w+/; "$first,{~$/}" }
sub k3($/) { g("IJ") }
is k3(1), 'I,IJ', 'each match in the callee is seen';

sub in-closure(Str $i) { (1,).map({ $i ~~ /^ \w/; $i ~~ /^ \w+/; ~$/ }).head }
sub k4($/) { in-closure("IJ") }
is k4(1), 'IJ', 'a block in the callee sees its routine\'s latest match';

# The routine whose `$/` is the parameter still keeps it.
sub keeps($/) { "ab" ~~ /a/; ~$/ }
is keeps("x"), 'x', 'a $/ parameter is left alone by a smartmatch';
sub keeps-in-block($/) { if 1 { "ab" ~~ /a/ }; for 1 { "ab" ~~ /b/ }; ~$/ }
is keeps-in-block("y"), 'y', 'and by one in its blocks';

class A { method term($/) { helper("ab") ~ "|" ~ ~$/ } }
sub helper($s) { $s ~~ /a/; $s ~~ /ab/; ~$/ }
is A.term("orig"), 'ab|orig', 'an action-style method calling a matching helper';
