use v6;
use Test;

plan 5;

# `does` on a Hash composes onto the shared node (ADR-20967), so a subscript
# through ANY holder of the hash reaches the role's AT-KEY, not only one
# through the variable `does` went through (#21224).

role Lc { method AT-KEY(::?ROLE:D: \k) { nextwith(k.lc) } }

my %h = a => 42;
my $s = %h;
%h does Lc;
is $s<A>, 42, 'a scalar holding the hash subscripts through the role';
is %h<A>, 42, 'the variable itself still does';

sub through-param(%p) { %p<A> }
is through-param(%h), 42, 'so does a parameter bound to it';

my %plain = a => 1;
my $p = %plain;
is-deeply $p<A>, Any, 'an uncomposed hash is untouched';

class Holder { has %.h }
my $o = Holder.new(h => (b => 7));
my %alias := $o.h;
%alias does Lc;
is $o.h<B>, 7, 'an attribute holding the composed hash sees the role';
