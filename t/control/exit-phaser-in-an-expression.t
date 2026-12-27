use v6;
use Test;

# An exit phaser written inside an expression, alone or as the `will` trait of
# a declaration, runs when the block around the expression exits.

plan 18;

my @log;
sub note-it($x) { @log.push: $x; $x }
sub logged(&code) { @log = (); code(); @log.join(' ') }

is logged({ note-it((my $v will leave { note-it("left $_") } = 5)); note-it('in') }), '5 in left 5',
    'will leave on a declaration given as an argument';
is logged({ my $x = (my $v will leave { note-it('left') } = 5) + 1; note-it($x) }), '6 left',
    'the declaration answers its variable';
is logged({ if (my $v will leave { note-it('left') } = 5) { note-it('body') }; note-it('after') }),
    'body after left', 'in the condition of an if, it belongs to the block around the if';
is logged({ for 1..2 { note-it((my $v will leave { note-it("left $_") } = $_ * 2)) } }),
    '2 left 2 4 left 4', 'in a loop, once for each iteration';
is logged({ note-it((my @v will leave { note-it("left $_") } = 5, 6).elems); note-it('in') }),
    '2 in left 5 6', 'an array';
is logged({ note-it((my $v will undo { note-it('undone') } = 5)); Nil }), '5 undone',
    'will undo';
is logged({ note-it((my $v will keep { note-it('kept') } = 5)); 1 }), '5 kept',
    'will keep';

sub routine { note-it((my $v will leave { note-it("left $_") } = 7)); note-it('in') }
is logged({ routine(); note-it('out') }), '7 in left 7 out', 'in a routine';

is logged({ note-it((LEAVE { note-it('left') }).defined); note-it('in') }), 'False in left',
    'a LEAVE block as an argument answers Nil and runs at the exit';
is logged({ note-it('a'); my $x = (LEAVE { note-it('first') }); LEAVE { note-it('second') }; note-it('b') }),
    'a b second first', 'it runs in reverse order with the other LEAVE blocks';
is logged({ my $x = 1 + (my $v will leave { note-it('trait') } = 5); LEAVE { note-it('block') }; note-it($x) }),
    '6 block trait', 'the traits run after the LEAVE blocks';

is logged({ my $x = (UNDO { note-it('undone') }); Nil }), 'undone', 'an UNDO block';
is logged({ my $x = (KEEP { note-it('kept') }); 1 }), 'kept', 'a KEEP block';
is logged({ for 1..2 { note-it((my $v will next { note-it('next') } = $_)) } }), '1 next 2 next',
    'will next';
is logged({ for 1..2 { note-it((my $v will last { note-it('last') } = $_)) } }), '1 2 last',
    'will last';
is logged({ note-it('a'); note-it((my $v will enter { note-it('entered') } = 5)) }), 'entered a 5',
    'will enter runs first, and the declaration answers its variable';
is logged({ note-it((my $v will enter { note-it('in') } will leave { note-it('out') } = 5)) }),
    'in 5 out', 'two traits';

my $unit = EVAL 'my @l; { @l.push((my $v will leave { @l.push("left") } = 3)); @l.push("in") }; @l.join(" ")';
is $unit, '3 in left', 'in an EVAL';
