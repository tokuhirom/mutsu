unit module AtomicsOfAModule;

# File-scope variables whose names a program uses for its own.
my atomicint $counter = 100;
my $held = 200;

sub step is export { $counter⚛++; ⚛$counter }
sub swap-held($new) is export { cas($held, $held, $new); $held }
sub swap-block is export { cas($held, { $_ + 1 }); $held }
sub store($new) is export { $counter ⚛= $new; $counter }
sub step-in-a-block is export { my &c = { $counter ⚛+= 10; ⚛$counter }; c() }
sub step-in-threads is export { await (^3).map: { start { $counter⚛++ for ^50 } }; $counter }
sub shadowed is export { my atomicint $counter = 1; $counter⚛++; $counter }

class Numbered is export {
    my atomicint $counter = 0;
    has $.id = ++⚛$counter;
    method made { ⚛$counter }
    method own { my atomicint $counter = 40; my &c = { $counter⚛++; cas($counter, 41, 50) }; c(); $counter }
    method in-a-block { my &c = { $counter⚛++; ⚛$counter }; c() }
}

# Routines with a variable of their own of that name, used from inner code.
sub own-in-closure is export { my atomicint $counter = 5; my &c = { $counter⚛++ }; c(); $counter }
sub own-in-pointy is export { my atomicint $counter = 5; my &c = -> $n { $counter ⚛+= $n }; c(3); $counter }
sub own-in-map is export { my atomicint $counter = 5; (^3).map({ $counter⚛++ }).eager; $counter }
sub own-in-threads is export { my atomicint $counter = 5; await (^4).map({ start { $counter⚛++ } }); $counter }
sub own-in-sub is export { my atomicint $counter = 5; my sub in { ++⚛$counter }; in(); $counter }
sub own-in-for is export { my $seen = 0; for 5, 7 -> atomicint $counter is copy { my &c = { $counter⚛++ }; c(); $seen += $counter }; $seen }
sub own-stored is export { my atomicint $counter = 5; my &c = { $counter ⚛= 9; ⚛$counter }; c() + $counter }
sub own-swapped is export { my $held = 5; my &c = { cas($held, { $_ + 1 }); $held }; c() * 10 + $held }
sub own-plain-read is export { my $counter = 5; my &c = { $counter }; my @m = (^2).map({ $counter }); c() + @m.sum }
sub own-int-read is export { my Int $counter = 5; my sub in { $counter }; $counter = 6; in() }
sub step-in-a-sub is export { my sub in { $counter⚛++ }; in(); $counter }
