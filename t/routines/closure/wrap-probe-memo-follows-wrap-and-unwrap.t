use Test;
use nqp;

plan 9;

# The wrap probe memoizes the routine a bare-name call reaches (#22667);
# the wrap chain is still read live on every call.

sub plain() { 'plain' }
sub other() { 'other' }

is plain(), 'plain', 'unwrapped call';
my $h = &plain.wrap(-> { 'w:' ~ callsame });
is plain(), 'w:plain', 'wrapped call';
is plain(), 'w:plain', 'wrapped call again';
&plain.unwrap($h);
is plain(), 'plain', 'unwrapped again';
is other(), 'other', 'another routine is untouched';

# A `$!do` rebind, as NativeCall's `is native` setup does.
sub target($x) { "target $x" }
sub body($x) { "bound $x" }
nqp::bindattr(&target, Code, '$!do', nqp::getattr(&body, Code, '$!do'));
is target(1), 'bound 1', 'a $!do-bound routine runs its body';
is target(2), 'bound 2', 'and keeps running it';

package P {
    our sub target($x) { "P $x" }
    is target(3), 'P 3', 'a same-named routine of another package is its own';
}
is target(4), 'bound 4', 'the bound one still answers outside';
