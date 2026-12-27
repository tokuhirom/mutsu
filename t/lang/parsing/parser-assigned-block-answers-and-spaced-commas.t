use Test;

# An assignment to what a block answers inside another list or initializer,
# and a comma that white space separates from a word that takes arguments.

plan 24;

{
    my $a = 1;
    my %h = a => do { $a } = 7, b => 2;
    is-deeply %h, {a => 7, b => 2}, 'the value of a pair takes one item';
    is $a, 7, 'and the variable is written';
}
{
    my $x = 1;
    EVAL 'my $z = do { $x } = 5, 6; is $z, 5, "an initializer takes one item"';
    is $x, 5, 'and so does the variable';
}
{
    my $x = 1;
    do { $x } = 5, 6;
    is-deeply $x, $(5, 6), 'a statement assigns the list';
    do { $x } = 7, 8 if True;
    is-deeply $x, $(7, 8), 'with a modifier';
    my $z = 0;
    $z = do { $x } = 1, 2;
    is-deeply $z, $(1, 2), 'under another assignment';
    try { $x } = 3, 4;
    is-deeply $x, $(3, 4), 'behind try';
    say-nothing(do { $x } = 9, 10);
    is-deeply $x, $(9, 10), 'as an argument';
    my @a = 0, do { $x } = 11, 12;
    is-deeply $x, $(11, 12), 'as the last item of a list';
}
sub say-nothing(*@) { }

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
is { proceed => 1, last => 2 }.elems, 2, 'the words are still keys';
