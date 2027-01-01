unit module CalledCode;

my %h = m => 1;
my @a = 1, 2;
my $s = 5;
our Int %c;
our Int @d;
our Int $i = 1;
my Int %fc;

class Caller is export {
    has &.cb;
    method attr   { &!cb() }
    method copied { my $c = &!cb; $c() }
    method getter { self.cb.() }
    method passed(&c) { c() }
}

sub inner-state is export { "{%h.raku} {@a.raku} $s" }

sub hash-to(\v) is export { %c = a => v; %c.raku }
sub array-to(\v) is export { @d = v, 1; @d.raku }
sub scalar-to(\v) is export { $i = v; $i }
sub my-hash-to(\v) is export { %fc = a => v; %fc.raku }
sub hash-expr(\v) is export { my $r = (%c = b => v); %c.raku }
sub block-to(\v) is export { { @d = v, 3 }(); @d.raku }

# A `.map` block with a `try` in a package block, then a store to the outer one.
module Nested {
    my $n = 1;
    our sub after-map { my $r = do { my $n = 5; (1,).map({ try { $n } })[0] }; $n = $n + 7; "$r $n" }
}
sub nested-after-map is export { Nested::after-map() }
