use Test;

# A required plain aggregate named parameter (`:@x!`, `:%x!`) binds the
# supplied container on the fast path, and a call that omits it still dies.

plan 14;

class T {
    method a(:@point!, :$jacobian) { @point.elems + ($jacobian // 0) }
    method h(:%opts!) { %opts.keys.sort.join(',') }
    method push-it(:@xs!) { @xs.push(99); @xs.elems }
    multi method m(:@point!, :$jacobian) { 'point' }
    multi method m(:$x!) { 'x' }
}

my $t = T.new;
my @point = 1, 2, 3;
my $jacobian = 10;

for ^3 {
    is $t.a(:@point, :$jacobian), 13, "required :\@point bound (iteration $_)";
}
is $t.a(point => (4, 5)), 2, 'a List value for a required :@x';
is $t.h(opts => %(b => 1, a => 2)), 'a,b', 'required :%opts';

my @xs = 1, 2;
is $t.push-it(:@xs), 3, 'in-place push inside the method';
is @xs.elems, 3, 'caller sees the push (same container)';

for ^2 {
    dies-ok { $t.a(:$jacobian) }, "omitting a required :\@point dies (iteration $_)";
}
throws-like { $t.a(:$jacobian) }, Exception,
    message => /point/, 'the error names the missing parameter';
dies-ok { $t.h() }, 'omitting a required :%opts dies';

is $t.m(:@point, :$jacobian), 'point', 'multi picks the :@point! candidate';
is $t.m(:x(1)), 'x', 'multi picks the :$x! candidate';
is $t.m(:@point), 'point', 'multi without the optional named';
