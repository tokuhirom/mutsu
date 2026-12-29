use Test;

# A character class that names a rule nothing declares dies where it is
# reached, which may be the end of the text.

throws-like { "" ~~ /<-nosuch>/ }, X::Method::NotFound, 'an empty text';
throws-like { "ab" ~~ /ab<-nosuch>/ }, X::Method::NotFound, 'behind the last character';
throws-like { "" ~~ /<[a]-nosuch>/ }, X::Method::NotFound, 'a class that takes the rule away';
nok "" ~~ /<-alpha>/, 'a built-in class matches nothing there';

grammar G {
    token TOP { x <-letter>? }
    token letter { <[a..z]> }
}
ok G.parse('x'), 'a class of a declared rule, at the end';
ok G.parse('x1'), 'and before another character';
nok G.parse('xa'), 'and before one of the rule';

# The truth of a regex that some code answers.
$_ = 'b';
my $regex = /a/;
my $same = { $_ };
nok $regex ~~ $same, 'a block that answers its topic, a regex';
nok ?$same($regex), 'the regex that a block answers';
is ($same($regex) ?? 'yes' !! 'no'), 'no', 'and in a condition';
sub identity($x) { $x }
nok ?identity($regex), 'the regex that a routine answers';
$_ = 'cab';
ok ?$same($regex), 'it matches the topic around it';

done-testing;
