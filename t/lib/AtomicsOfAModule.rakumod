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
