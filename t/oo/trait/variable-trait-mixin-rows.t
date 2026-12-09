use Test;

# ADR-11276 §9.242: a `Variable` a trait handler mixes a role into keeps
# answering `name`, `var` and `block` through the wrapped `Variable`, by every
# call route, and a role that declares one of them wins.

plan 9;

my @seen;

role Extra { method extra { 'extra' } }
multi trait_mod:<is>(Variable $v, :$probed!) {
    $v does Extra;
    @seen.push: $v.name;
    @seen.push: $v.var.^name;
    @seen.push: $v.block.^name;
    @seen.push: $v.extra;
    my $m = 'name';
    @seen.push: $v."$m"();
    @seen.push: ($v,)».name.head;
    @seen.push: $v.?block.^name;
}
my $x is probed;

is @seen[0], '$x', 'name through the mixin';
is @seen[1], 'Any', 'var through the mixin';
is @seen[2], 'Block', 'block through the mixin';
is @seen[3], 'extra', "the role's own method";
is @seen[4], '$x', 'a dynamic name reaches the same answer';
is @seen[5], '$x', 'a hyper call reaches the same answer';
is @seen[6], 'Block', 'a .? call reaches the same answer';

my $named;
role Renamed { method name { 'renamed' } }
multi trait_mod:<is>(Variable $v, :$renamed!) {
    $v does Renamed;
    $named = $v.name;
}
my $y is renamed;
is $named, 'renamed', "a role's own name wins over the Variable's";

multi trait_mod:<is>(Variable $v, :$seeded-mixin!) {
    $v does Extra;
    $v.var = $seeded-mixin;
}
my $z is seeded-mixin(3);
is $z, 3, 'var assignment through the mixin';
