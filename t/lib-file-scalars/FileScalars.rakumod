unit module FileScalars;
my $n = 0; my Int $i = 0; my $s = ''; my $any; my int $nat = 9223372036854775806; my $big = 9223372036854775806;
my UInt $u = 1; my Int(Str) $co = 1; my $d is default(42) = 1; my $f = 1.5; my $str = 'az';
my constant C = 5; my \term = 7; my $bound := $n; our $o = 1; my $shared = 0; my @l = 1,2; my $ref := @l[0];
my $w where * < 5 = 1;
sub inc is export { $n++ }
sub pre is export { ++$n }
sub dec is export { $n-- }
sub add($k) is export { $n += $k }
sub get is export { $n }
sub asg($v) is export { $n = $v }
sub ti is export { $i++; $i }
sub tbad is export { $i = 'x' }
sub tadd($k) is export { $i += $k }
sub cat($k) is export { $s ~= $k }
sub undefi is export { $any++; $any }
sub undefadd is export { my $r = ($any //= 5); $any += 2; $r }
sub natinc is export { $nat++; $nat }
sub biginc is export { $big++; $big }
sub udec is export { $u-- ; $u }
sub coer is export { $co = '12'; $co++; $co }
sub dflt is export { $d = Nil; $d++; $d }
sub frac is export { $f++; $f }
sub strinc is export { $str++; $str }
sub cinc is export { C++ }
sub tinc is export { term++ }
sub binc is export { $bound++; $n }
sub oinc is export { $o++; $FileScalars::o }
sub rinc is export { $ref++; @l[0] }
sub winc is export { $w++; $w }
sub shadow is export { my $n = 100; $n++; $n }
sub shadowp($n is copy) is export { $n++; $n }
sub ro($n) is export { $n++ }
sub nested is export { my $c = 0; my sub h { $c++; $n++ }; h; h; $c }
sub blk is export { for ^2 { $n += 1 }; if True { $n++ }; $n }
sub clos is export { my &c = { $n++ }; c(); c(); $n }
sub par is export { await (^4).map: { start { for ^50 { atomic() } } }; $shared }
my $lock = Lock.new;
sub atomic { $lock.protect: { $shared++ } }
sub rec($k) is export { $n++; rec($k - 1) if $k; $n }
sub viatopic is export { $_++ with $n; $n }
sub minmax($k) is export { $n max= $k; $n }
sub listy is export { $any = (1, 2); $any = [3]; $any.push(4); $any.elems }
sub evaly is export { EVAL '$n++'; $n }
sub rebind is export { my $z = 5; $bound := $z; $bound++; $z }
