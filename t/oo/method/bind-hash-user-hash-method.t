use Test;

# `my %x := $o.hash` calls a user-defined `hash` method (#22157); the `%$o`
# spelling still binds the hash a scalar holds.

plan 5;

class H { has %!h = a => 1; method hash { %!h } }
my $o = H.new;
my %x := $o.hash;
is %x.WHAT.^name, 'Hash', 'the user method result is bound';
is %x<a>, 1, 'with its contents';

my $m = { a => 1 };
my %h := %$m;
%h<b> = 2;
is $m<b>, 2, '%$m binds the same hash';

my %g := $m.hash;
is %g<b>, 2, 'a written .hash on a Hash binds it';

class E { method hash { my % = k => 'v' } }
my %e := E.new.hash;
is %e<k>, 'v', 'on a call result too';
