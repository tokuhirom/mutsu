use Test;

# After a `:g` substitution `$/` is the List of every Match, so `$0` is
# `$/[0]`, the first Match itself (with its own captures), and `$1` the
# second (#19861). A single substitution still publishes the Match's own
# captures. Every expected value was checked against rakudo.

plan 14;

my $t = "a1 b22 c333";

is $t.subst(/ (\w) (\d+) /, { "[$1$0]" }, :g), '[1a] [22b] [333c]',
    'the replacement block sees each match\'s captures';
is ~$0, 'a1', '$0 after .subst(:g) is the first Match';
is ~$0[0], 'a', '...whose own first capture is $0[0]';
is ~$0[1], '1', '...and second capture $0[1]';
is ~$1, 'b22', '$1 is the second Match';
ok $/ ~~ List, '$/ is a List';

{
    my $u = $t;
    $u ~~ s:g/ (\w) (\d+) /<$1$0>/;
    is $u, '<1a> <22b> <333c>', 's:g/// replaces every match';
    is ~$2, 'c333', '$2 after s:g/// is the third Match';
}

$t.subst(/ (\w) (\d+) /, 'x', :x(2));
is ~$1, 'b22', ':x(2) also leaves a List of Matches';

$t.subst(/ (\w) (\d+) /, 'x', :nth(2));
is ~$0, 'b', ':nth(2) leaves one Match, whose $0 is its capture';

$t.subst(/ (\w) (\d+) /, 'x');
is ~$0, 'a', 'a single .subst publishes the Match\'s captures';

$t.subst(/ (\w) $<n>=(\d+) /, 'x', :g);
is $<n>.exception.message, 'Type List does not support associative indexing.',
    '$<n> after :g subscripts the List';

# After a closure substitution and then a `:g` one, `$0` is the `:g` List's
# first Match, read through `$/` (no numbered entry is published per match).
{
    my $x = "abc".subst(/(b)/, { $0 ~ $0 });
    "abcb".subst(/(b)/, 'X', :g);
    is ~$0, 'b', '$0 after a closure .subst then a :g .subst';
    is $1.from, 3, '$1 is the second Match of the :g List';
}
