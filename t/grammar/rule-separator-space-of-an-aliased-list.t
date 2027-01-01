use Test;

# The blank in front of the `%` of `$<n>=(a)+ % ","` is not significant in a
# rule, and the list does not give items back. The blank behind the separator
# belongs to it, as for a list without an alias.

plan 14;

my rule named { $<n>=(a)* % "," }
is ~("ab" ~~ /^ <named> /), "a", 'matches before another letter';
is ~("a  " ~~ /^ <named> /), "a", 'takes no blank at the end';
is ~("a , a" ~~ /^ <named> /), "a", 'takes no blank before the separator';
is ~("a, a b" ~~ /^ <named> /), "a, a", 'takes one behind it';

my rule plain { (a)* % "," }
is ~("a  " ~~ /^ <plain> /), "a  ", 'without an alias the blank at the end counts';

my rule array { @<n>=<alpha>+ %% "," }
is ~("a,a  b" ~~ /^ <array> /), "a,a", '@<n>= and %%';
my rule number { $0=[a]+ % "," }
is ~("a,a  b" ~~ /^ <number> /), "a,a", '$0=';
my rule ranged { $<n>=(a)**1..2 % "," }
is ~("a,a  b" ~~ /^ <ranged> /), "a,a", '**1..2';

my rule followed { $<n>=(a)* % "," b }
ok "a,ab" ~~ /^ <followed> $/, 'a term behind the list follows at once';
nok "a,a b" ~~ /^ <followed> $/, '... without a blank';
is "a,ab".match(/^ <followed> /)<followed><n>.join("|"), "a|a", 'the items';

my rule greedy { $<n>=<alpha>+ % "," a }
nok "a,a" ~~ /^ <greedy> /, 'the list gives no item back';
my rule grouped { [ $<n>=(a)+ % "," ] b }
ok "a,a b" ~~ /^ <grouped> $/, 'a group around it takes the blank behind';
my rule before { b $<n>=(a)+ % "," }
ok "b a,a" ~~ /^ <before> $/, 'so does the term in front';
