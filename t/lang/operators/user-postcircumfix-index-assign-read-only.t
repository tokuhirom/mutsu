use v6;
use Test;

# rakudo dispatches `$obj[$i] = $v` as the three-argument assignment form
# `postcircumfix:<[ ]>($obj, $i, $v)`. A candidate that only reads -- two
# arguments, or a slurpy slice reader like upstream NativeCall's
# `(CArray:D \array, *@pos)` -- is never called for the assignment; CORE's
# candidate assigns through ASSIGN-POS. A three-positional candidate is.
plan 7;

my @log;

class C {
    has @.store;
    method AT-POS($i) is raw { @log.push: "AT-POS $i"; @!store[$i] }
    method ASSIGN-POS($i, \v) { @log.push: "ASSIGN-POS $i"; @!store[$i] = v }
}
multi sub postcircumfix:<[ ]>(C:D \c, $pos) is raw is default {
    @log.push: "read $pos"; c.AT-POS($pos)
}
multi sub postcircumfix:<[ ]>(C:D \c, *@pos) is raw {
    @log.push: "slice"; @pos.map: { c.AT-POS($_) }
}

my $c = C.new;
$c[1] = 5;
is-deeply @log, ['ASSIGN-POS 1'], 'an assignment calls only ASSIGN-POS';
is-deeply $c.store, [Any, 5], 'and stores the value';

@log = ();
my $i = 2;
$c[$i] = 6;
is-deeply @log, ['ASSIGN-POS 2'], 'a variable index likewise';

@log = ();
my $x = $c[1];
is-deeply @log, ['read 1', 'AT-POS 1'], 'a read still goes through the read candidate';
is $x, 5, 'and answers the element';

# An assignment form for another class does not make the read candidate of
# this one run.
class A { method ASSIGN-POS($i, \v) { @log.push: "A.ASSIGN-POS $i" } }
multi sub postcircumfix:<[ ]>(A:D \a, $pos, $v) { @log.push: "A assign $pos" }

@log = ();
$c[3] = 7;
is-deeply @log, ['ASSIGN-POS 3'], 'an unrelated assignment form does not run the read candidate';

@log = ();
my $a = A.new;
$a[4] = 1;
is-deeply @log, ['A assign 4'], 'a three-positional candidate takes the assignment';
