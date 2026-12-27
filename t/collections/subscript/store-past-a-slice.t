use v6;
use Test;

# A slice before the last subscript of a store: `[ ]` after it picks one of its
# keys, `{ }` after it is refused, since a slice is a List (#24736).

plan 33;

my $refused = /'Type List does not support associative indexing'/;

{
    my %h;
    throws-like { %h<a b><x> = 5 }, Exception, '%h<a b><x>', message => $refused;
    is-deeply %h, {}, 'no key "a b"';
}
throws-like { my %h; %h{1..2}<x> = 5 }, Exception, '%h{1..2}<x>', message => $refused;
throws-like { my %h; %h{*}<x> = 5 }, Exception, '%h{*}<x>', message => $refused;
throws-like { my %h; my @k = 1, 2; %h{@k}<x> = 5 }, Exception, '%h{@k}<x>', message => $refused;
throws-like { my %h; %h{()}<x> = 5 }, Exception, '%h{()}<x>', message => $refused;
throws-like { my %h; %h{"a" ... "c"}<x> = 5 }, Exception, '%h{"a" ... "c"}<x>', message => $refused;
throws-like { my %h; %h<a><b c><x> = 5 }, Exception, '%h<a><b c><x>', message => $refused;
throws-like { my %h; %h<a b><x><y> = 5 }, Exception, '%h<a b><x><y>', message => $refused;
throws-like { my %h; %h<a b><x y> = 1, 2 }, Exception, '%h<a b><x y>', message => $refused;
throws-like { my %h; %h<a b><x> //= 5 }, Exception, '%h<a b><x> //=', message => $refused;
throws-like { my %h; %h<a b>[0, 1]<x> = 5 }, Exception, '%h<a b>[0, 1]<x>', message => $refused;
throws-like { my @a; @a[0, 1]<x> = 5 }, Exception, '@a[0, 1]<x>', message => $refused;
throws-like { my @a = 1, 2; @a[*]<x> = 5 }, Exception, '@a[*]<x>', message => $refused;
throws-like { my $h = {}; $h<a b><x> = 5 }, Exception, '$h<a b><x>', message => $refused;
throws-like { my %h{Any}; %h{1, 2}<x> = 5 }, Exception, 'an object hash', message => $refused;
{
    class Own does Associative {
        has %.data;
        method AT-KEY($key) { %!data{$key} //= {} }
    }
    my $own = Own.new;
    throws-like { $own<a b><x> = 5 }, Exception, 'an object with its own AT-KEY', message => $refused;
}

{ my %h; %h<a b>[1] = 5; is-deeply %h, {b => 5}, '%h<a b>[1]' }
{ my %h; %h<a b>[*-1] = 5; is-deeply %h, {b => 5}, '%h<a b>[*-1]' }
{ my %h; %h<a b>[0]<x> = 5; is-deeply %h, {a => {x => 5}}, '%h<a b>[0]<x>' }
{ my %h; %h<a b>[*-1]<x> = 5; is-deeply %h, {b => {x => 5}}, '%h<a b>[*-1]<x>' }
{ my %h; %h<a b>[1]<x>[1] = 5; is %h<b><x>[1], 5, '%h<a b>[1]<x>[1]' }
{ my %h; %h<a><b c>[1] = 5; is-deeply %h, {a => {c => 5}}, '%h<a><b c>[1]' }
{ my %h; %h<a><b c>[1]<x> = 5; is-deeply %h, {a => {c => {x => 5}}}, '%h<a><b c>[1]<x>' }
{ my %h; %h{1..2}[0]<x> = 5; is-deeply %h, {1 => {x => 5}}, '%h{1..2}[0]<x>' }
{ my %h = a => {}; %h{*}[0]<x> = 5; is-deeply %h, {a => {x => 5}}, '%h{*}[0]<x>' }
{ my %h; %h<a b>[0, 1] = 5, 6; is-deeply %h, {a => 5, b => 6}, '%h<a b>[0, 1]' }
throws-like { my %h; %h<a b>[5]<x> = 5 }, X::Assignment::RO, 'past the end of the slice';

{ my @a = [1, 2], [3, 4]; @a[0, 1][1][0] = 5; is-deeply @a, [[1, 2], [5, 4]], '@a[0, 1][1][0]' }
{ my @a = [1, 2], [3, 4]; @a[*][1][0] = 5; is-deeply @a, [[1, 2], [5, 4]], '@a[*][1][0]' }
{ my @a = [1, 2], [3, 4]; @a[0..1][1][0] = 5; is-deeply @a, [[1, 2], [5, 4]], '@a[0..1][1][0]' }

{ my %h; %h{any <a b>}<x> = 5; is-deeply %h, {a => {x => 5}, b => {x => 5}}, '%h{any <a b>}<x>' }
{ my %h{Any}; my $key = [1, 2]; %h{$key}<x> = 5; is %h{$key}<x>, 5, 'one key that is an Array' }
