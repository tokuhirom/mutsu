use Test;

# A placeholder in a phaser over a bare statement (`LEAVE say $^a`) is a
# parameter of the block around it (#24709).

my @log;
sub logged(&code) { @log = (); code(); @log.join(' ') }

sub leaves { LEAVE @log.push: $^a }
sub enters { ENTER @log.push: $^a }
sub checks { PRE $^a > 1; 5 }
is logged({ leaves 3 }), '3', 'LEAVE in a sub';
is logged({ enters 3 }), '3', 'ENTER in a sub';
is checks(3), 5, 'PRE in a sub';
dies-ok { checks 1 }, '... which it refuses';

my &block = { LEAVE @log.push: $^a; $^b };
is &block.arity, 2, 'the parameters are the block\'s';
is logged({ block 4, 5 }), '4', 'LEAVE in a block';

is logged({ for 1..2 { NEXT @log.push: $^a } }), '1 2', 'NEXT in a loop';
is logged({ for 1..2 { LEAVE @log.push: $^a } }), '1 2', 'LEAVE in a loop';
is logged({ for 1..2 { LAST @log.push: $^a } }), '2', 'LAST in a loop';
is logged({ for 1..4 { LAST @log.push: $^a + $^b } }), '7', 'LAST with two placeholders';
is logged({ { NEXT @log.push: $^a; LAST @log.push: 'l' } for 1..2 }), '1 2 l',
    'the block of a for modifier';

for 'sub f { LEAVE { $^a } }', 'for 1..2 { NEXT { $^a } }' -> $code {
    throws-like { EVAL $code }, X::Placeholder::Block, "'$code': the phaser's own block takes none";
}

done-testing;
