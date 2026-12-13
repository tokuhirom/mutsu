use Test;

# A method call that pushes no caller frame of its own (its body never
# reads `callframe`) still counts as a frame for a routine it calls:
# `callframe(2)` from a sub called in a method is the method's caller, at
# the line of the method call. It used to run past the stack into the
# setting frame (line 1). BDD::Behave's doubles record their call site
# this way. Checked against rakudo.

plan 4;

sub caller-of-caller { callframe(2) }
class C {
    method via-sub { caller-of-caller() }
    method direct  { callframe(1) }
}
my $c = C.new;

my $line = $?LINE + 1;
my $frame = $c.via-sub;
is $frame.line, $line, 'callframe(2) from a sub in a method is the method call site';
is $frame.code.name, '<unit>', '...in the mainline';

$line = $?LINE + 1;
is $c.direct.line, $line, 'callframe(1) in a method is its call site';

sub wrapper { $c.via-sub }
$line = $?LINE - 1;
is wrapper().line, $line, 'through a sub, the frame is the line in that sub';
