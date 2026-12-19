use Test;

# Named `is copy` parameters and named aliases (`:fb(:$functional-bounds)`)
# bound by the fast binders: each call gets its own copy, and an argument
# under either name of an alias binds both.

plan 13;

class T {
    method cp(:@p is copy, :$j is copy) { @p.push(1); $j = 5; "{@p.elems} $j" }
    method h(:%h is copy) { %h<new> = 1; %h.elems }
    method al(Bool:D :fb(:$functional-bounds) = False, :$axis = Nil) {
        "$functional-bounds {$axis // '-'} {%_.keys.sort.join(',')}"
    }
    method both(:@point is copy, :$jacobian is copy, Bool:D :fb(:$functional-bounds) is copy = False --> Map:D) {
        $jacobian *= 2;
        $functional-bounds = !$functional-bounds;
        @point = @point.map(* + 1);
        %(:@point, :$jacobian, :$functional-bounds)
    }
}

my $t = T.new;
my @a = 1, 2;
my $x = 1;
is (^3).map({ $t.cp(:p(@a), :j($x)) }).join('|'), '3 5|3 5|3 5', 'is copy: a fresh copy per call';
is "{@a.elems} $x", '2 1', 'is copy: the caller is untouched';
my %hh = a => 1;
is (^3).map({ $t.h(:h(%hh)) }).join, '222', 'a hash is copy';
is %hh.elems, 1, 'the caller hash is untouched';

is $t.al(:fb), 'True - ', 'the alias name';
is $t.al(:functional-bounds), 'True - ', 'the inner name';
is $t.al(:!fb, :axis(2)), 'False 2 ', 'with another named argument';
is $t.al(), 'False - ', 'the default';
is $t.al(:fb, :zz), 'True - zz', 'only the unknown key lands in %_';
is (^10).map({ $t.al(|($_ %% 2 ?? (:fb) !! (:!functional-bounds))) }).join(','),
    (^10).map({ $_ %% 2 ?? 'True - ' !! 'False - ' }).join(','), 'alternating names at one site';
dies-ok { $t.al(:fb(3)) }, 'the alias keeps its type check';

my @point = 1e0, 2e0;
my $jacobian = 3e0;
my %r = $t.both(:@point, :$jacobian, :fb);
is "{%r<point>} {%r<jacobian>} {%r<functional-bounds>}", '2 3 6 False', 'copy and alias together';
is "{@point} $jacobian", '1 2 3', 'the caller variables are untouched';
