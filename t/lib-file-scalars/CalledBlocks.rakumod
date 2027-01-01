unit module CalledBlocks;

# Variables spelled like the program's, beside code of the program that the
# module calls.
my %h = mod => 1;
my $n = 100;
our @a = 1, 2;
my @b = 1, 2;

sub call-it(&code) is export { code() }
class Keeper is export {
    has &.cb;
    method attr { &!cb() }
    method getter { self.cb.() }
}
sub module-state is export { (%h.sort.raku, $n, @a.raku, @b.raku).join(' ') }
sub reset-b is export { @b = 1, 2; $n = 100 }

sub started is export { start { my @b; @b[0] = 8 }.result; @b.push(7); @b.raku }
sub called is export { my $r = { my @b; @b[0] = 8 }; $r(); @b.push(7); @b.raku }
sub mapped is export { (1,).map({ my @b; @b[0] = 8 }).eager; @b.push(7); @b[0]++; @b.raku }
sub scalar is export { start { my $n = 3; $n++ }.result; $n++; $n }
