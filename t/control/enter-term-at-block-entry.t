use Test;

# An ENTER written as a term runs when the block it stands in is entered,
# before the block's first statement (#23768).

plan 25;

my @log;
sub note-it($what, $value = $what) { @log.push($what); $value }
sub logged(&code) { @log = (); code(); @log.join(' ') }

{
    sub f { note-it 1; my $x = ENTER { note-it 2; 3 }; note-it $x }
    is logged(&f), '2 1 3', 'a routine';
    is logged(&f), '2 1 3', '... on every call';
    is logged({ note-it 1; my $x = ENTER { note-it 2; 3 }; note-it $x }), '2 1 3', 'a closure';
    is logged({ { note-it 1; my $x = ENTER { note-it 2; 3 }; note-it $x } }), '2 1 3', 'a bare block';
    is logged({ if 1 { note-it 1; my $x = ENTER { note-it 2; 3 }; note-it $x } }), '2 1 3', 'an if block';
    is logged({ if 0 { my $x = ENTER { note-it 2; 3 } } else { note-it 4 } }), '4', '... that is not entered';
    is logged({ given 5 { note-it 1; my $x = ENTER { note-it 2; $_ }; note-it $x } }), '2 1 5', 'a given block';
    is logged({ my $r = do { note-it 1; my $x = ENTER { note-it 2; 3 }; $x }; note-it $r }), '2 1 3', 'a do block';
    is logged({ (1, 2).map({ note-it 'b'; my $x = ENTER { note-it 'e'; $_ }; note-it $x }).eager }),
        'e b 1 e b 2', 'a .map block';
    is logged({ for 1, 2 { note-it 'b'; my $x = ENTER { note-it 'e'; $_ }; note-it $x } }),
        'e b 1 e b 2', 'a for block';
    is logged({ note-it 1; my $x = ENTER note-it 2, 3; note-it $x }), '2 1 3', 'without a block';
}
{
    is logged({ note-it 1; note-it((ENTER note-it 'a') ~ (ENTER note-it 'b')) }), 'a b 1 ab',
        'several terms run in source order';
    is logged({ note-it 1; my $x = ENTER { note-it 2; 3 }; ENTER note-it 4; note-it $x }), '2 4 1 3',
        '... also with a statement';
    is logged({ note-it 1; LEAVE note-it(ENTER note-it 2); note-it 3 }), '2 1 3 2',
        'a term in a LEAVE runs on entry to the block around it';
    is logged({ note-it 1; note-it(ENTER note-it 2) if 1 }), '2 1 2',
        'a term under a statement modifier too';
}
{
    my @a = do { ENTER (1, 2, 3) };
    is @a.elems, 3, 'the value of an ENTER block';
    my @b = do { my @x = ENTER (1, 2, 3); @x };
    is @b.elems, 3, 'a list value stays a list';
    my $r = do { my $x = ENTER { my $y = 4; $y + 1 }; $x };
    is $r, 5, 'a block with a variable of its own';
    is (do { (ENTER my $t = 3) + $t }), 6, 'a declaration in the term is the block\'s';
}
is EVAL('my @l; @l.push(1); my $x = ENTER { @l.push(2); 3 }; "@l[] $x"'), '2 1 3', 'the mainline of an EVAL';
is EVAL('my @l; @l.push(1); ENTER @l = 2, 3; "@l[]"'), '2 3 1', 'an ENTER of an EVAL runs before its statements';
is EVAL('my $t; ENTER $t = 5; $t'), 5, 'an ENTER of an EVAL sets a plain variable';
is EVAL('my $n = 1; ENTER $n = 5; $n'), 1, '... whose own initializer runs after it';
is EVAL('my $u = 1; ENTER 2'), 2, 'a trailing ENTER is the value of the EVAL';
{
    my $order = '';
    my @r = gather { $order ~= 'b'; ENTER $order ~= 'e'; take 3 };
    is "$order @r[]", 'eb 3', 'an ENTER in a gather block';
}
