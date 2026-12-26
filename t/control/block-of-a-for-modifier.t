use Test;

# `{ ... } for LIST` is the same loop as `for LIST { ... }`: the block is the
# loop's own, with its phasers, its `state` variables and its signature (#24709).

my @log;
sub note-down(*@x) { @log.push: @x.join }
sub logged(&code) { @log = (); code(); @log.join(' ') }

is logged({ { FIRST note-down 'f'; NEXT note-down 'n'; LAST note-down 'l' } for 1..2 }),
    'f n n l', 'FIRST, NEXT and LAST run';
is logged({ { NEXT note-down 'n'; next if $_ == 1; note-down 'b' } for 1..2 }),
    'n b n', 'NEXT runs for a next';
is logged({ { LAST note-down 'l'; last if $_ == 1; note-down 'b' } for 1..2 }),
    'l', 'LAST runs for a last';
is logged({ { ENTER note-down 'e'; LEAVE note-down 'l'; NEXT note-down 'n'; note-down 'b' } for 1..2 }),
    'e b l n e b l n', 'ENTER and LEAVE run beside NEXT';
is logged({ { LAST note-down 'l' } for () }), '', 'an empty loop runs none';

{
    @log = ();
    my @values = ({ NEXT note-down 'n'; LAST note-down 'l'; $_ * 5 } for 1..2);
    is @values, (5, 10), 'the loop gives its values';
    is @log.join(' '), 'n n l', '... and runs its phasers';
}

is ({ state $n = 0; $n++ } for 1..3), (0, 1, 2), 'a state variable lives through the loop';
is ({ $^a + $^b } for 1..4), (3, 7), 'two placeholders take two elements';

is logged({ -> $x { NEXT note-down "n$x"; LAST note-down 'l'; note-down $x } for 1..2 }),
    '1 n1 2 n2 l', 'a pointy block';
is logged({ -> $x, $y { NEXT note-down 'n'; note-down $x, $y } for 1..4 }),
    '12 n 34 n', 'a pointy block with two parameters';

for '{ @log.push: $^b, $^a } for 1..3', 'for 1..3 { @log.push: $^b, $^a }' -> $code {
    throws-like { EVAL $code }, Exception, message => /'Too few positionals'/,
        "'$code' has one element too few";
}

{
    my $x = 1;
    { my $x = $_; } for 2..3;
    is $x, 1, 'a declaration of the block stays in it';
}

done-testing;
