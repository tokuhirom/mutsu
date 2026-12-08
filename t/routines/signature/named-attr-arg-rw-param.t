use Test;

# An attribute passed as a named argument binds an `is rw` named parameter
# to the attribute's own container, as a positional one does (#20421;
# DOM::Tiny's `_parse($html, :$!xml)`).

plan 8;

sub f(:$a! is rw) { $a = 1 }
sub ro(:$a) { $a }
sub rw2(:$a! is rw, :$b) { $a = 7; $b }
sub fwd(|c) { f(|c) }
sub g($x is rw, :$y! is rw) { $x = 2; $y = 3 }

class C {
    has $.a is rw;
    has $!b = 5;
    method colon { f(:$!a); $!a }
    method arrow { f(a => $!a); $!a }
    method readonly { ro(a => $!b) }
    method mixed { my $r = rw2(:$!a, :$!b); "$!a $r $!b" }
    method forwarded { fwd(:$!a); $!a }
    method both { g($!b, :y($!a)); "$!b $!a" }
}

is C.new.colon, 1, ':$!a writes through to the attribute';
is C.new.arrow, 1, 'a => $!a writes through to the attribute';
is C.new.readonly, 5, 'a read-only named parameter reads the value';
is C.new.mixed, '7 5 5', 'only the rw named parameter is written';
is C.new.forwarded, 1, 'through a |c capture';
is C.new.both, '2 3', 'a positional and a named attribute together';

my $c = C.new;
f(a => $c.a);
is $c.a, 1, 'an rw accessor as a named argument';

class D { has $.x = 4; method go { ro(a => $!x) = 1 } }
dies-ok { D.new.go }, 'a read-only named parameter is not a container';
