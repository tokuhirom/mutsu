use Test;

# A subscript store through a non-rw user accessor that returns a container
# of its own goes into that container and is dropped with it, as in rakudo,
# instead of dying with "method is not rw" (#21257).

plan 7;

class Copy {
    has %.h;
    has @.a;
    method h { %!h.clone }
    method a { @!a.clone }
}
my $c = Copy.new;
lives-ok { $c.h<lost> = 1 }, 'a hash element store through a copy lives';
nok $c.h<lost>:exists, 'and does not reach the attribute';
lives-ok { $c.a[0] = 5 }, 'an array element store through a copy lives';
is $c.a.elems, 0, 'and does not reach the attribute';

class Fresh { has %!h; method h { my %c = %!h; %c } }
my $f = Fresh.new;
$f.h<k> = 3;
is-deeply $f.h, {}, 'a hash built in the method takes the store and drops it';

class Shared { has %.h; method h { %!h } }
my $s = Shared.new;
$s.h<k> = 3;
is-deeply $s.h, { k => 3 }, 'a method returning the attribute hash still stores into it';

class Plain { has %.h }
my $p = Plain.new;
$p.h<k> = 4;
is-deeply $p.h, { k => 4 }, 'a generated accessor still stores into its attribute';
