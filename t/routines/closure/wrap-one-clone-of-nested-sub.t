use Test;

plan 4;

# Each entry of a scope makes a new clone of a routine it declares, and a
# run-time .wrap stays on the clone it was made on -- also when the other
# clone was handed out before the wrap (#20889).

sub mk($n) { sub g { "g$n" }; &g }
my $a = mk(1);
my $b = mk(2);
$a.wrap(-> |c { '[' ~ callsame() ~ ']' });
is $a(), '[g1]', 'the wrapped clone runs its wrapper';
is $b(), 'g2', 'a clone made by another entry does not';

my $c = mk(3);
is $c(), 'g3', 'nor does a clone made after the wrap';

sub run-it($n) { sub h { "h$n" }; my $h = &h; $h.wrap(-> |c { '<' ~ callsame() ~ '>' }) if $n == 1; h() }
is run-it(1) ~ run-it(2), '<h1>h2', 'a by-name call runs the wrap of its own entry only';
