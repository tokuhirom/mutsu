use Test;

# Matching a `.map` or `.grep` against a type, a code value or a Pair does not
# run its block; an exception of the block is not lost (#24280).

plan 23;

my $n = 0;
sub mapped { $n = 0; (1..3).map({ $n++; $_ }) }

{
    my $r = mapped;
    ok $r ~~ Seq, 'a type object matches';
    is $n, 0, '... without running the block';
    nok $r !~~ Seq, 'the negated match';
    is $n, 0, '... does not run it either';
    ok $r ~~ Seq | Int, 'a Junction of types';
    is $n, 0, '... does not run it';
    ok $r ~~ *.defined, 'a WhateverCode is handed the Seq';
    is $n, 0, '... unread';
    ok ($r ~~ :defined), 'a Pair calls its method';
    is $n, 0, '... on the unread Seq';
    ok $r === $r, 'identity';
    ok $r.can('map'), '.can';
    is $n, 0, '... read nothing';
    is-deeply $r.List, (1, 2, 3), 'the elements are still there';
    is $n, 3, '... and the block ran once for each';
}
{
    my $r = mapped;
    ok $r.so, '.so';
    is $n, 1, '... asks for one element';
}
{
    my $r = mapped;
    ok $r ~~ (1, 2, 3), 'a list compares the elements';
    is $n, 3, '... so it reads them';
}

my $dies = 'a'.map({ die 'from the block' });
ok $dies ~~ Seq, 'a Seq whose block dies is a Seq';
throws-like { $dies.elems }, X::AdHoc, message => 'from the block', 'and still dies when read';
throws-like { 'a'.map({ die 'from the block' }) ~~ 'a' }, X::AdHoc,
    message => 'from the block', 'a match that reads the elements reports the exception';
nok 'a'.map({ die 'from the block' }) ~~ (1, 2), 'a List matcher answers False, as in Rakudo';
