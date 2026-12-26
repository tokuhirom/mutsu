use Test;

# The phasers of a `gather` body run when the body does.

plan 7;

my @log;
my @a = gather { LEAVE { @log.push('leave') }; take 1; take 2 };
is-deeply @a, [1, 2], 'a body with a LEAVE gives its values';
is-deeply @log, ['leave'], 'LEAVE runs once, at the end';

@log = ();
my $s = gather { LEAVE { @log.push('leave') }; take 1; take 2 };
is $s[0], 1, 'the first value of a body with a LEAVE';
is-deeply @log, [], 'LEAVE does not run while the body is suspended';
is $s.elems, 2, 'the rest of its values';
is-deeply @log, ['leave'], 'LEAVE runs when the body ends';

@log = ();
@a = gather { UNDO { @log.push('undo') }; KEEP { @log.push('keep') }; take 1; Nil };
is-deeply @log, ['undo'], 'a body that ends in Nil runs UNDO';
