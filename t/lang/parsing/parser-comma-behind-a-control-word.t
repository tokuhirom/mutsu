use Test;

# A comma that white space separates from a word that takes arguments.

plan 15;

for 'last , 3', 'next , 3', 'redo , 3', 'proceed , 3', 'succeed , 3', 'say (last , 1)',
    '{ next , 1 }', "last\n, 3", 'use Test; done-testing , 3' -> $source {
    throws-like $source, X::Syntax::InfixInTermPosition, $source.raku, infix => ',';
}

throws-like 'nosuch / 3', Exception, 'a slash behind an unknown name starts a regex',
    message => /'Regex not terminated'/;
throws-like 'nosuch ^^= 3', Exception, 'and ^^ is a doubled prefix',
    message => /'redundant prefix'/;

my $n = 0;
for 1..3 { $n++; (last, 3) }
is $n, 1, 'a comma that touches the word makes a list';
$n = 0;
for 1..3 { $n++; last if $n == 2, 3 }
is $n, 1, 'a comma behind a modifier belongs to its condition';
is { proceed => 1, last => 2 }.elems, 2, 'the words are still keys';
is (next => 1, last => 2).elems, 2, 'in a list';
