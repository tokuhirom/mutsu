use Test;

# A role mixed into an existing object (`but`, runtime `does`) brings its own
# attributes. They live alongside the class's own ones, so accessors, `is rw`
# accessors, `$!x` in role methods and call-site caches all see them, on
# every object of the mixin type and through every alias.

plan 15;

class E { has $.parent; has $.name; }
role W {
    has Str $.ns is rw;
    has $.count = 0;
    method prefix() {
        if not $!ns.defined {
            $!ns = self.parent.defined ?? self.parent.prefix !! 'root';
        }
        $!ns
    }
    method bump() { $!count++ }
}

my $root = E.new(name => 'r') but W;
my $p = $root;
$p = E.new(name => "c$_", parent => $p) but W for ^3;

is $p.name, 'c2', 'class accessor on a mixin object';
is $p.parent.name, 'c1', 'class accessor through a chain of mixin objects';
my @seen = (^20).map: { $p.prefix };
is @seen.unique.join, 'root', 'role method reading its attribute, repeated at one call site';
is $p.parent.parent.ns, 'root', 'role attribute written by a role method on an inner object';
$p.ns = 'x';
is $p.ns, 'x', 'is rw role accessor stores';
is $p.parent.ns, 'root', 'store on one mixin object leaves the other alone';
$p.bump for ^5;
is $p.count, 5, 'role attribute default then postfix increments';
is $root.count, 0, 'another object of the mixin type keeps its own default';

my $orig = E.new(name => 'o');
my $m = $orig but W;
is $orig.name, 'o', 'but leaves the original untouched';
nok $orig ~~ W, 'original does not do the role';
is $m.name, 'o', 'but copies the class attributes';

my $obj = E.new(name => 'd');
my $alias := $obj;
$obj does W;
$obj.ns = 'in-place';
is $alias.ns, 'in-place', 'runtime does: an alias sees the role attribute';
is $alias.name, 'd', 'runtime does: class attribute still readable';

my @names = ($m, $p, $root, $obj).map: *.name;
is @names.join(','), 'o,c2,r,d', 'one call site over several mixin objects';

is-deeply $m.raku.contains('ns'), True, '.raku lists the role attribute';
