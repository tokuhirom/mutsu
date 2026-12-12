use Test;

# `$obj(args) = value` calls the object's `CALL-ME` and assigns into the
# container an `is rw` CALL-ME hands back (#21252, Hash::MultiValue's
# `%t('b') = 8, 9`).

plan 10;

class ProxyStore {
    has %.h;
    method CALL-ME($k) is rw {
        my $s = self;
        Proxy.new(
            FETCH => method () { $s.h{$k} },
            STORE => method (*@n) { $s.h{$k} = @n.join(",") },
        )
    }
}

my $c = ProxyStore.new;
$c('x') = 1;
is $c('x'), '1', 'assigning to an rw CALL-ME result stores through its Proxy';
$c('y') = 2, 3;
is $c.h<y>, '2,3', 'a list assignment reaches the Proxy STORE';
is ($c('z') = 9), '9', 'the assignment returns the assigned value';

class Slots does Associative {
    has %.h;
    method CALL-ME($k) is rw { %!h{$k} }
}

my $s = Slots.new;
$s('a') = 5;
is $s.h<a>, 5, 'an rw CALL-ME returning a hash element assigns into it';
$s('a') += 2;
is $s.h<a>, 7, 'a compound assignment writes through the same container';

my %bound := Slots.new;
%bound('k') = 'v';
is %bound.h<k>, 'v', 'a %-sigiled binding of the object assigns through CALL-ME';

class NotRw {
    has $.v = 1;
    method CALL-ME($k) { $!v }
}
throws-like { NotRw.new()('a') = 3 }, X::Assignment::RO,
    'a CALL-ME that is not rw refuses the assignment';

# Routine callables keep their own rules.
my $x = 0;
sub rw-sub($n) is rw { $x }
my &f = &rw-sub;
f(1) = 4;
is $x, 4, 'an rw sub called through a code variable still assigns';
my $g = &rw-sub;
$g(1) = 6;
is $x, 6, 'an rw sub called through a scalar still assigns';
sub plain($n) { $x }
throws-like { my $p = &plain; $p(1) = 8 }, X::Assignment::RO,
    'a plain sub refuses the assignment';
