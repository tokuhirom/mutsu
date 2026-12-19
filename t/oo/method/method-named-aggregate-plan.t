use Test;

# Methods called with named arguments whose values are variables (`:$x`,
# `k => $v`) or containers (`:@point`, `:%opts`) replay their call plan; each
# kind keys its own plan, and a plain `:@x`/`:%x` shares the caller's
# container as a positional `@x`/`%x` does.

plan 16;

class T {
    method sum(:@point, :$scale) { @point.sum * $scale }
    method grow(:@point) { @point.push(9); @point.elems }
    method set(:%opts) { %opts<seen> = True; %opts.elems }
    method ctx(:$context) { $context.^name }
    method rebind(:$x) { $x }
    method four(:@point, :$jacobian, :$context, Bool :$functional-bounds = True) {
        "{@point.elems} {$jacobian} {$context.^name} {$functional-bounds}"
    }
}

my $t = T.new;
my @point = 1, 2, 3;
my @p := @point;
my $scale = 2;
is (^20).map({ $t.sum(:@point, :$scale) }).sum, 240,
    'array and scalar named arguments in a loop';
is $t.sum(:point(@p), :scale(3)), 18, 'a literal scalar after variables';

my @g;
$t.grow(:point(@g)) for ^5;
is @g.elems, 5, 'a push through a named @ parameter reaches the caller';
is $t.grow(:point([1, 2])), 3, 'a literal array argument';

my %o;
$t.set(:opts(%o)) for ^3;
ok %o<seen>, 'a store through a named % parameter reaches the caller';

my $c = T.new;
is (^10).map({ $t.ctx(context => $c) }).unique.join, 'T', 'a variable in a k => $v pair';
is $t.ctx(context => 42), 'Int', 'then a literal of another type';
is $t.ctx(context => $c), 'T', 'and the variable again';

my $x = 1;
my @seen = (^6).map({ $x = $_; $t.rebind(:$x) });
is @seen.join(','), '0,1,2,3,4,5', 'a variable read anew on every call';
my $w = 5;
is $t.rebind(x => $w), 5, 'a container value binds what it holds';

dies-ok { $t.grow(:point(5)) }, 'a scalar into a named @ parameter still dies';
dies-ok { $t.set(:opts(5)) }, 'a scalar into a named % parameter still dies';

my Int @typed = 1, 2;
is $t.sum(:point(@typed), :scale(1)), 3, 'a typed array argument';

is (^5).map({ $t.four(:point(@p), :jacobian(1e0), context => $c, :!functional-bounds) }).unique.join,
    '3 1 T False', 'four named arguments';
is $t.four(:point(@p), :jacobian(2), context => $c), '3 2 T True', 'an omitted Bool default';
is $t.four(:jacobian(2), context => $c), '0 2 T True', 'an omitted named @ parameter is empty';
