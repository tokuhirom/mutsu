use Test;

# An `is rw` / `|c` argument binds the caller's variable's container
# (ADR-19693 D1) even after an atomic variable exists somewhere else in the
# program: an atomic is a fact of its own name, so it does not send every
# other variable's rw argument down the by-name route. The caller's reads of
# the promoted variable (plain reads, string compares, closures, method calls)
# all see the callee's writes, and the atomic itself still behaves atomically.

plan 12;

my atomicint $hits = 0;
$hits⚛++;

sub set-rw($x is rw, $v) { $x = $v }
sub relay(|c) { set-rw(|c) }

class Box {
    method !fill(%o, Str $s is rw) { $s = 'filled' without $s; %o<n> = 1 }
    method run {
        my Str $s;
        my %o;
        self!fill(%o, $s);
        $s
    }
}

{
    my $a = 1;
    set-rw($a, 5);
    is $a, 5, 'an is rw argument is written through';
    ok $a eq '5', '...and a string compare reads the new value';
    set-rw($a, 'x');
    is $a, 'x', 'a second call writes the same variable again';
}

{
    my $b = 'old';
    relay($b, 'new');
    is $b, 'new', 'a |c relay to an is rw parameter writes through';
    my &peek = { $b };
    relay($b, 'later');
    is peek(), 'later', 'a closure over the variable sees the write';
}

is Box.new.run, 'filled', 'a private method is rw parameter fills the caller variable';

{
    my Int $t = 1;
    throws-like { set-rw($t, 'str') }, X::TypeCheck::Assignment,
        'the caller variable keeps its type constraint through the rw bind';
    is $t, 1, '...and the failed store leaves it unchanged';
}

{
    my $count = 0;
    sub bump($c is rw) { $c++ }
    bump($count) for ^5;
    is $count, 5, 'an rw increment in a loop';
}

# The atomic variable itself.
await (^4).map: { start { $hits⚛++ for ^100 } };
is ⚛$hits, 401, 'the atomic counter is still atomic';
sub read-atomic($v) { $v }
is read-atomic($hits), 401, 'and an atomic read through a call';
cas $hits, 401, 0;
is ⚛$hits, 0, 'cas on the atomic';
