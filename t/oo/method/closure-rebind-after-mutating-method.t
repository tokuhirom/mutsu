use v6;
use Test;

# A mutating method call on a variable that a closure rebinds with `:=` used
# to store the updated object over the variable's binding cell. A later
# rebind from the closure then never reached the outer frame, which kept the
# old object (ArrayHash's t/array-hash.t, #22557).

plan 4;

class C is Array { }
my @array;
my &init = { @array := C.new(1, 2, 3) };
init(); @array.pop; init();
is @array.elems, 3, 'rebind after a mutating call on an Array subclass';

my $i = 0;
class D does Positional { has $.id = ++$i; has @!a handles <elems> = 1, 2 }
my @d;
my &init-d = { @d := D.new };
init-d(); @d.elems; init-d();
is @d.id, 2, 'rebind after a handles-delegated call (@ variable)';

my $s;
my &init-s = { $s := D.new };
init-s(); $s.elems; init-s();
is $s.id, 4, 'rebind after a handles-delegated call ($ variable)';

sub in-sub {
    my @b;
    my &init-b = { @b := D.new };
    init-b(); @b.elems; init-b();
    @b.id
}
is in-sub(), 6, 'the same inside a routine';
