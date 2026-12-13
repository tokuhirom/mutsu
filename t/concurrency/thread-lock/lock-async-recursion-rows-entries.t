use Test;

# `Lock::Async.protect-or-queue-on-recursion` and
# `.with-lock-hidden-from-recursion-check` are method-table rows (ADR-21132
# slice 5): every entry reaches them, not only a direct call compiled by the VM.

plan 6;

my $l = Lock::Async.new;
my @log;
$l.protect-or-queue-on-recursion({
    @log.push('outer');
    $l.protect-or-queue-on-recursion({ @log.push('inner') });
    @log.push('after');
});
is @log, <outer after inner>, 'a recursive call is queued until the outer block ends';

is $l.with-lock-hidden-from-recursion-check({ 7 }), 7,
    'with-lock-hidden-from-recursion-check answers the block';

my $name = 'with-lock-hidden-from-recursion-check';
is $l."$name"({ 8 }), 8, 'a quoted method name reaches the row';

is $l.^find_method('with-lock-hidden-from-recursion-check')($l, { 9 }), 9,
    '.^find_method reaches the row';

my @found;
$l.^find_method('protect-or-queue-on-recursion')($l, { @found.push(1) });
is @found, [1], '.^find_method reaches protect-or-queue-on-recursion';

ok Lock::Async.^can('protect-or-queue-on-recursion'), '.^can sees the row';
