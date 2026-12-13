use Test;

# Receiver classification (ADR-21132 D5): which value a method call is made on
# when the receiver is a container. Pins the behaviour the VM's call-method ops
# share through `vm_receiver_classify.rs`.

plan 12;

my Int $x = 3;
is $x.VAR.WHAT.^name, 'Scalar', '.VAR.WHAT is the Scalar';
is $x.VAR.^name, 'Scalar', '.VAR.^name is Scalar';
ok $x.VAR.^isa(Scalar), '.VAR.^isa describes the Scalar';
ok $x.VAR.isa(Scalar), '.VAR.isa describes the Scalar';

my @a = 1, 2;
my @b = 3, 4;
@a.push(@b);
is @a[2].raku, '$[3, 4]', 'a renderer sees an itemized element\'s Scalar';
is @a[2].elems, 2, 'other methods read through it';

my $r = $(1..5);
ok $r.ACCEPTS(3), 'an itemized Range answers its own ACCEPTS';
is $r.raku, '1..5', 'and renders as the Range';
is (1, 2).item.raku, '$(1, 2)', 'an itemized List renders its itemization';

my %h;
sub f($k) is rw { %h{$k} }
f('x').push: 5;
is-deeply %h, %(x => [5]), 'a push onto a missing entry token vivifies the entry';

is 42."WHAT"().^name, 'Int', 'a quoted pseudo-method answers natively';

my $p := Proxy.new(FETCH => { 7 }, STORE => -> $, $ { });
is $p + 1, 8, 'a Proxy receiver is fetched for an ordinary call';
