use Test;

# ADR-22739: `%!h = %p` in a specialized method body, as
# ML::TriesWithFrequencies' `setChildren` makes it: a typed hash attribute,
# refilled in place. Each call runs in sink position, past the tier's
# settling count.

plan 10;

role Node {
    has $.k;
    has Node %.children;
    method setChildren(%ch) { %!children = %ch; self }
}
class T does Node {}

class Plain {
    has %.h;
    method set(%p) { %!h = %p; self }
}

my $t = T.new(k => 0);
my %src = a => T.new(k => 1), b => T.new(k => 2);
for ^300 { $t.setChildren(%src) }
is $t.children.keys.sort.join(','), 'a,b', 'the entries are copied in';

my $held = $t.children;
my %next = c => T.new(k => 3);
for ^5 { $t.setChildren(%next) }
is $held.keys.join(','), 'c', 'a holder of the attribute sees the refill';

%next<d> = T.new(k => 4);
is $t.children.keys.sort.join(','), 'c', 'the attribute is a copy, not the source';

is $t.children.of.^name, 'Node', 'the element type stays';

throws-like { $t.setChildren(%(x => 42)) }, X::TypeCheck,
    'a value of the wrong type still dies';
is $t.children.keys.join(','), 'c', 'a failed assignment leaves the attribute';

my $p = Plain.new;
for ^300 { $p.set(%(x => $_, y => 'v')) }
is $p.h<x>, 299, 'an untyped hash attribute';
is $p.h.keys.sort.join(','), 'x,y', 'its keys';

# A value bound with `:=` is a shared cell; the copy snapshots it.
my $cell = T.new(k => 5);
my %bound;
%bound<e> := $cell;
for ^5 { $t.setChildren(%bound) }
$cell = T.new(k => 6);
is $t.children<e>.k, 5, 'a bound value is copied, not shared';
%bound<e> = T.new(k => 7);
is $t.children<e>.k, 5, 'the source cell stays apart from the attribute';
