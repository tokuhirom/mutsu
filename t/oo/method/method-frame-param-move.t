use Test;

plan 6;

# Parameter values of lean method frames are moved into their slot
# instead of cloned; each parameter must still read its own argument.
class C {
    method two($a, $b) { "$a-$b" }
    method twice($a) { $a ~ $a }
    method pass($a, $b) { self.two($b, $a) }
    method copy($a is copy) { $a ~= '!'; $a }
    method arr(@a) { @a.push(9); @a.elems }
    method nest($a) { my $c = { $a ~ 'x' }; $c() ~ $a }
}

my $c = C.new;
is $c.two('p', 'q'), 'p-q', 'two positionals bind in order';
is $c.twice('z'), 'zz', 'a parameter read twice';
is $c.pass(1, 2), '2-1', 'parameters passed on to another method';
my $s = 'w';
is $c.copy($s) ~ $s, 'w!w', 'is copy does not touch the caller';
my @a = 1, 2;
is $c.arr(@a) ~ @a.elems, '33', 'array parameter shares the caller array';
is $c.nest('n'), 'nxn', 'a parameter captured by a closure';
