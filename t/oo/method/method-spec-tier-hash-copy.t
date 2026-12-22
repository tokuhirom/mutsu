use Test;

# `my %h = self.m` in a hot method: the specialized body copies the hash the
# call returned, as the frame's declaration does (ADR-22989).

plan 9;

class C {
    has %.store = a => 1, b => 2;
    has $.nil-at = 0;
    has $.calls is rw = 0;
    method shared { $!calls++; %!store }
    method fresh(:$context = Nil --> Map:D) { %(min => [1], max => [2]) }
    method one { 1 }
    method take { my %h = self.shared; %h<a> = 50; self.one }
    method sum { my %h = self.shared; %h<a> + %h<b> }
    method back { my %h = self.fresh(context => Nil); return %h }
    method odd($i) { $i == 400 ?? Nil !! $i == 401 ?? (x => 9) !! %!store }
    method mixed($i) { my %h = self.odd($i); %h.elems }
}

my $c = C.new;
my $ones = 0;
$ones += $c.take for ^600;
is $ones, 600, 'every call finished';
is $c.calls, 600, 'the source ran once per call';
is-deeply $c.store, {a => 1, b => 2}, 'the copy is not the source';

my $sum = 0;
$sum += $c.sum for ^600;
is $sum, 1800, 'entries read from the copy';
$c.store<a> = 10;
is $c.sum, 12, 'a later change to the source is seen by the next copy';

my @back = (^600).map({ $c.back });
is-deeply @back[599], {min => [1], max => [2]}, 'a returned copy';
@back[599]<min> = 3;
is-deeply @back[598], {min => [1], max => [2]}, 'each call has its own hash';

my @elems = (^399).map({ $c.mixed($_) });
is @elems.sum, 798, 'a hash each time';
is $c.mixed(401), 1, 'then a Pair';
