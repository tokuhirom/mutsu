unit module FileElements;
# Routines that store into elements of the file's own arrays and hashes.
my %h = k => 1;
my @a = 1, 2, 3;
my Int %ih;
my Int @ia = 1, 2;
my %dh is default(7);
my @da is default(8);
my %kh{Int};
my num @na = 1e0, 2e0;
my @shaped[3];
our %oh = k => 1;
our @oa = 1, 2;
my %swapped = k => 1;
my &seen = { %h.elems + @a.elems };

sub plain-hash($k) is export { %h{$k} = $k; %h{$k} }
sub plain-array($i) is export { @a[$i] = $i; @a[$i] }
sub step-hash($k) is export { %h{$k}++; %h{$k} }
sub step-array($i) is export { ++@a[$i]; @a[$i] }
sub add-hash($k) is export { %h{$k} += 2; %h{$k} }
sub join-array($i) is export { @a[$i] ~= 'x'; @a[$i] }
sub or-hash($k) is export { %h{$k} //= 9; %h{$k} }
sub nil-hash($k) is export { %h{$k} = Nil; %h{$k}.raku }
sub typed-hash($k, $v) is export { %ih{$k} = $v; %ih{$k} }
sub typed-array($i, $v) is export { @ia[$i] = $v; @ia[$i] }
sub default-hash($k) is export { %dh{$k} = 1; %dh{$k} = Nil; %dh{$k} }
sub default-array($i) is export { @da[$i] = 1; @da[$i] = Nil; @da[$i] }
sub keyed($k) is export { %kh{$k} = 'v'; %kh.keys.map(*.^name).unique.join }
sub store-native($i, $v) is export { @na[$i] = $v; @na[$i] }
sub shaped($i) is export { @shaped[$i] = $i; @shaped[$i] }
sub our-hash($k) is export { %oh{$k} = 5; %oh{$k} }
sub our-array($i) is export { @oa[$i] = 5; @oa[$i] }
sub own-hash($k) is export { my %h = own => 1; %h{$k} = 2; %h.elems }
sub block-array($i) is export { { my @a = 7, 8; @a[$i] = 2 }; @a[$i] }
sub nested($k) is export { my sub inner { %h{$k} = 'n' }; inner; %h{$k} }
sub recursive($n) is export { @a[$n] = $n; $n ?? recursive($n - 1) !! @a[0] }
sub swap($k) is export { my %new = s => 1; %swapped := %new; %swapped{$k} = 1; %swapped.elems }
sub counted($k) is export { %h{$k} = 1; seen() }
sub in-loop is export { for ^3 -> $i { @a[$i] = $i * 2 }; @a[^3].join(',') }
sub reset-plain is export { %h = k => 1; @a = 1, 2, 3 }
sub file-state is export {
    (%h, %ih, %dh, %kh, %oh, %swapped).map(*.sort.map({ .key ~ '=' ~ .value.raku }).join(' ')).join('|')
        ~ '|' ~ (@a, @ia, @da, @na, @shaped, @oa).map(*.raku).join('|')
}
