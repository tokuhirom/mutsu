use Test;

plan 6;

# An optional method call (`.?name`) at a hot site: a receiver whose class
# has the method calls it, one whose class lacks it answers Nil, and a
# site that sees both kinds of receiver keeps telling them apart.

class Has { has $.n = 0; method m { $!n + 1 } }
class Lacks { has $.n = 0 }
role R { method m { 'from role' } }

my $h = Has.new(n => 41);
my @got = (^5).map({ $h.?m });
is-deeply @got, [42 xx 5], 'a class with the method answers its result every time';

my $l = Lacks.new;
my @miss = (^5).map({ $l.?m });
is-deeply @miss, [Nil xx 5], 'a class without the method answers Nil every time';

my @mixed = (^6).map({ ($_ %% 2 ?? $h !! $l).?m });
is-deeply @mixed, [42, Nil, 42, Nil, 42, Nil], 'one site with both kinds of receiver';

my $m = Lacks.new but R;
my @roles = (^4).map({ ($_ %% 2 ?? $m !! $l).?m });
is-deeply @roles, ['from role', Nil, 'from role', Nil], 'a mixin that adds the method';

class Dies { method m { die 'inner' } }
my $d = Dies.new;
for ^3 { try $d.?m }
throws-like { $d.?m }, X::AdHoc, message => 'inner', 'an exception from the found method still propagates';

class Chain { has $.parent; method up { self.parent.?up // 'top' } }
my $c = Chain.new(parent => Chain.new(parent => Chain.new));
is (^4).map({ $c.up }).join(','), 'top,top,top,top', 'a recursive optional call down a chain';
