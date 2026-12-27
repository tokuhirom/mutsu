use v6;
use Test;

# The loop that ends a routine, or a block that answers a value, drops what its
# body answers without sinking it: a lazy Seq does not run, a Failure does not
# throw and a `sink` method is not called. Everywhere else a loop sinks it.

plan 32;

my @log;
class Seen { method sink { @log.push: 'sunk' } }
sub failing { fail 'no' }
sub lazily { (1, 2).map: { @log.push: $_ } }
sub logged(&code) { @log = (); code(); @log.join(',') }

sub for-seq { for 1 { lazily() } }
is logged({ for-seq(); 1 }), '', 'a for loop that ends a sub';
sub for-modifier { lazily() for 1 }
is logged({ for-modifier(); 1 }), '', 'a for modifier';
sub while-seq { my $i = 0; while $i++ < 1 { lazily() } }
is logged({ while-seq(); 1 }), '', 'a while loop';
sub c-style { loop (my $i = 0; $i < 1; $i++) { lazily() } }
is logged({ c-style(); 1 }), '', 'a loop with three parts';
sub repeat-seq { repeat { lazily() } while False }
is logged({ repeat-seq(); 1 }), '', 'a repeat loop';
sub nested { for 1 { for 1 { lazily() } } }
is logged({ nested(); 1 }), '', 'a loop that ends a loop';
sub in-if { if 1 { for 1 { lazily() } } }
is logged({ in-if(); 1 }), '', 'a loop in the `if` that ends a sub';
sub if-in-loop { for 1 { if 1 { my $x = 3; lazily() } } }
is logged({ if-in-loop(); 1 }), '', 'an `if` that ends the loop body';
sub block-in-loop { for 1 { { lazily() } } }
is logged({ block-in-loop(); 1 }), '', 'a bare block that ends the loop body';
sub when-in-loop { for 1 { when 1 { lazily() }; 5 } }
is logged({ when-in-loop(); 1 }), '', 'a `when` of the loop body';
sub objects { for 1, 2 { Seen.new } }
is logged({ objects(); 1 }), '', 'no `sink` method is called';
class M { method m { for 1 { lazily() } } }
is logged({ M.m; 1 }), '', 'a method';
my &pointy = -> { for 1 { lazily() } };
is logged({ pointy(); 1 }), '', 'a pointy block';
is logged({ my @a = (1,).map({ for 1 { lazily() } }); 1 }), '', 'the block of a map';
is logged({ my $x = do { for 1 { lazily() } }; 1 }), '', 'a do block whose value is taken';
is logged({ await start { for 1 { lazily() } }; 1 }), '', 'the block of a start';

sub failure { for 1 { failing() } }
lives-ok { failure(); 1 }, 'a Failure there does not throw';
sub failure-leave { for 1 { LEAVE @log.push: 'leave'; failing() } }
is logged({ failure-leave(); 1 }), 'leave', 'nor beside a LEAVE';
sub phaser-last { for 1 { lazily(); NEXT @log.push: 'next' } }
is logged({ phaser-last(); 1 }), '1,2,next', 'a phaser written last makes the loop sink';
sub phaser-first { for 1 { NEXT @log.push: 'next'; lazily() } }
is logged({ phaser-first(); 1 }), 'next', 'one before the last statement does not';
sub failure-catch { for 1 { CATCH { default { @log.push: 'caught' } }; failing() } }
is logged({ failure-catch(); 1 }), '', 'nor does the CATCH of the loop body see it';
is-deeply (sub { for 1 { 5 } })(), Nil, 'the sub answers Nil';

sub followed { for 1 { lazily() }; 1 }
is logged({ followed(); 1 }), '1,2', 'a loop that a statement follows sinks';
sub returns-nil(--> Nil) { for 1 { lazily() } }
is logged({ returns-nil(); 1 }), '1,2', 'and one in a sub that answers Nil by its signature';
is logged({ { for 1 { lazily() } }; 1 }), '1,2', 'a loop that ends a bare block';
is logged({ do { for 1 { lazily() } }; 1 }), '1,2', 'a loop that ends a do statement';
is logged({ gather { for 1 { lazily() } }; 1 }), '1,2', 'a loop that ends a gather';
sub not-last { for 1 { failing(); 5 } }
dies-ok { not-last(); 1 }, 'a Failure that does not end the loop body throws';
dies-ok { followed-failure(); 1 }, 'and so does one in a loop that a statement follows';
sub followed-failure { for 1 { failing() }; 1 }

my $a = 1;
do { let $a = 2; 3 };
is $a, 2, 'a let in a do statement keeps to the value of the block';

is logged({ EVAL 'class InBody { (1, 2).map({ @log.push: $_ }) }'; 1 }), '',
    'the last statement of a class body is not sunk';
is logged({ EVAL 'module InModule { (1, 2).map({ @log.push: $_ }) }'; 1 }), '',
    'nor is that of a module body';
