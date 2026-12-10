use Test;

# `.classify` / `.categorize` with `:into(%h)` copy the rebuilt buckets into
# the caller's hash node itself (ADR-19693 D1, stage 5), so every holder of
# that hash sees them without a by-name write. Expected values are rakudo
# 2026.11's.

plan 8;

my %h;
(1..6).classify({ $_ %% 2 ?? 'even' !! 'odd' }, :into(%h));
is-deeply %h.sort.List, (even => [2, 4, 6], odd => [1, 3, 5]), 'a mainline hash';

sub inner {
    my %g;
    my &peek = { %g.elems };
    <a bb cc>.categorize(*.chars, :into(%g));
    peek() ~ ' ' ~ %g.keys.sort.join(',');
}
is inner(), '2 1,2', 'a closure over the hash sees the buckets';

class C { method go { my %k; (1..3).classify(* > 1, :into(%k)); %k.keys.sort.join(',') } }
is C.new.go, 'False,True', 'inside a method';

my %pre = x => [0];
(1, 2).classify({ 'x' }, :into(%pre));
is-deeply %pre<x>, [0, 1, 2], 'existing buckets are extended';

my %alias := %pre;
(3,).classify({ 'y' }, :into(%alias));
is-deeply %pre.keys.sort.List, <x y>, 'a := alias writes the hash it is bound to';

my $bh = BagHash.new;
<a a b>.classify(*.Str, :into($bh));
is-deeply $bh.sort.List, (a => 2, b => 1), 'a BagHash target';

my @sizes;
for ^2 { my %l; (1..$_+1).classify(* %% 2, :into(%l)); @sizes.push(%l.elems) }
is-deeply @sizes, [1, 2], 'a fresh hash on each loop iteration';

sub classify-in(%target) { (1..4).classify(* %% 2, :into(%target)); %target.elems }
my %passed;
classify-in(%passed);
is %passed.elems, 2, 'a hash parameter writes the caller hash';
