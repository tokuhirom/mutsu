use Test;

# `does` on an Array or Hash reblesses the shared node, so every holder of
# that object sees the role, whichever variable `does` went through
# (ADR-20967).

plan 40;

role Q { has $.n is rw = 1; method q { 42 } }
role R { method r { 7 } }

# A `$` holder made before `does` through a parameter.
my @c = 1; my $s = @c;
sub f(@a) { @a does Q }
f(@c);
is $s.^name, 'Array+{Q}', 'a $ copy of the reference sees the role';
is @c.^name, 'Array+{Q}', 'the caller variable sees the role';
@c.push(5);
is $s.^name, 'Array+{Q}', 'still after a push';
is-deeply $s.List, (1, 5), 'the push reached both holders';

# `does` through a `$` scalar.
my $x = [1, 2]; my $y = $x; $x does Q;
is $y.^name, 'Array+{Q}', '$x does Q is seen through $y';
is $y.q, 42, 'the role method is callable through the other holder';
ok $y ~~ Q, 'smartmatch through the other holder';
ok $y.does(Q), '.does through the other holder';
is $y.WHAT.^name, 'Array+{Q}', '.WHAT through the other holder';

# Role attribute state lives on the node.
$s.n = 9;
is @c.n, 9, 'a role attribute written through one holder is read through another';

# Successive `does` accumulate.
@c does R;
is $s.^name, 'Array+{Q}+{R}', 'a second does accumulates';
is $s.r, 7, 'the second role method through the other holder';
is $s.q, 42, 'the first role method is still there';
is $s.n, 9, 'and the first role attribute keeps its value';

# Hashes.
my %h = a => 1; my $hs = %h; %h does Q;
is $hs.^name, 'Hash+{Q}', 'a hash holder sees the role';
is $hs.q, 42, 'the role method through the hash holder';
is $hs<a>, 1, 'the hash keeps its contents';

# Caller variables through every parameter kind.
sub raw-p($v is raw) { $v does R }
sub sigilless(\v) { v does R }
sub hash-p(%v) { %v does R }
my @p1 = 1; raw-p(@p1);
ok @p1 ~~ R, 'is raw parameter';
my @p2 = 1; sigilless(@p2);
ok @p2 ~~ R, 'sigilless parameter';
my %p3 = a => 1; hash-p(%p3);
ok %p3 ~~ R, '% parameter';

proto pr(|) {*}
multi pr(@v) { @v does R }
my @p4 = 1; pr(@p4);
ok @p4 ~~ R, 'through a proto';

# A captured closure variable.
my @cap = 1;
my &g = { @cap.^name };
my $alias = @cap; $alias does Q;
is g(), 'Array+{Q}', 'a closure sees the role on its captured variable';

# An attribute.
class Holder { has @.items; method name { @!items.^name } }
my @shared = 1, 2;
my $holder = Holder.new(items => @shared);
$holder.items does Q;
is $holder.name, 'Array+{Q}', 'the attribute sees a role given through its accessor';

# Copies are new objects.
my @d = @c;
is @d.^name, 'Array', 'list assignment builds a plain array';
is @c.List.^name, 'List', '.List is a plain List';
is @c[0..0].^name, 'List', 'a slice is plain';
my %copy = %h;
is %copy.^name, 'Hash', 'hash assignment builds a plain hash';

# `.clone` keeps the type.
my @o = 1, 2; @o does Q;
my $cl = @o.clone;
is $cl.^name, 'Array+{Q}', '.clone keeps the composition';
my $cl-alias = $cl;
is $cl-alias.^name, 'Array+{Q}', 'and a holder of the clone sees it';
@o.push(3);
is $cl.elems, 2, 'the clone is its own node';
# Rakudo's Array.clone/Hash.clone is a shallow nqp::clone: the role
# attribute's container is shared with the original.
$cl.n = 3;
is @o.n, 3, 'the clone shares the role attribute with the original';
my %ho = a => 1; %ho does Q;
my $hcl = %ho.clone;
is $hcl.^name, 'Hash+{Q}', 'a hash clone keeps the composition';
$hcl.n = 4;
is %ho.n, 4, 'and shares the role attribute';

# Identity is unchanged.
my @w = 1, 2; my $before = @w.WHICH; my $wa = @w;
@w does Q;
ok $wa === @w, 'the holders are still the same object';
is @w.WHICH.Str.split('|').tail, $before.Str.split('|').tail, 'the identity number is kept';

# `does` returns the aggregate.
my @ret = 1;
my $r = (@ret does Q);
is $r.^name, 'Array+{Q}', 'does returns the composed aggregate';
ok $r === @ret, 'the same object';

# A role over a composition that already does it.
my @tw = 1; my $tw = @tw;
@tw does R; @tw does R;
is $tw.^name, 'Array+{R}+{R}', 'composing a role twice nests, seen through the other holder';
is $tw.r, 7, 'and still dispatches';
is @tw.elems, 1, 'the array keeps its elements';
