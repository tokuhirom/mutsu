use Test;

# `$!` is the routine's: a block with a CATCH or CONTROL phaser is not a `try`
# and leaves it, and the block's value, alone (#23153).

plan 15;

sub error(&code) { code() andthen .message orelse 'none' }

is error({ { CATCH { default { } }; try die "x" }; $! }),   'x', 'a try in a block with CATCH';
is error({ { CONTROL { default { } }; try die "x" }; $! }), 'x', 'a try in a block with CONTROL';
is error({ my $r = do { CONTROL { default { } }; try die "x" }; $! }), 'x', 'in a do block';
is error({ if 1 { CATCH { default { } }; try die "x" }; $! }), 'x', 'in an if body';
is error({ for 1 { CATCH { default { } }; try die "x" }; $! }), 'x', 'in a loop body';
is error({ try die "o"; { CATCH { default { } }; my $z = 1 }; $! }), 'o', 'an earlier error stays';
is error({ try die "o"; { CATCH { default { } }; try 1 }; $! }), 'none', 'an inner try that succeeds resets it';
is error({ try die "o"; { CATCH { default { } }; die "q" }; $! }), 'q', 'the caught exception is the new error';
is error({ try die "o"; try { CATCH { default { } }; 1 }; $! }), 'o', 'a try with a CATCH of its own leaves it';

sub soft { CATCH { default { flunk 'CATCH ran' } }; Failure.new("soft") }
my $soft = soft;
nok $soft.handled, 'a Failure a routine with CATCH returns is not handled';
$soft.so;
my $in-do = do { CATCH { default { flunk 'CATCH ran' } }; Failure.new("soft") };
nok $in-do.handled, 'nor one a do block with CATCH gives';
$in-do.so;
my $control = do { CONTROL { default { } }; Failure.new("soft") };
nok $control.handled, 'nor one a do block with CONTROL gives';
$control.so;

my @caught;
{ CATCH { default { @caught.push(.message) } }; Failure.new("sunk") }
is @caught, 'sunk', "a Failure sunk as the block's last statement reaches its CATCH";
my $tried = try { Failure.new("tried") };
is $!.message, 'tried', 'try takes the Failure';
nok $tried.defined, 'and has no value';
