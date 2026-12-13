use Test;

plan 3;

# #21617: a type-object `new` of the user-new lane's shape (`method new(*%_)`
# forwarding into `bless`) keeps that specialized lane even though a public
# call on a type object is also admitted into the plain-method lane and its
# plan. The first call must keep its ctor nomination through the plain lane's
# generation refresh, or the plan memo shadows the lane for good.

my $src = q:to/END/;
class Spec { has $.spec; submethod TWEAK(:$!spec) { } }
class Dist is Spec {
    has $.name; has @.resources; has %!meta;
    method new(*%_) { self.bless(|%_, :meta(%_)) }
    submethod TWEAK(:%!meta, :@!resources --> Nil) { @!resources = @!resources.map(*.flat); }
}
my $c = 0;
for 1..5 -> $i { my $d = Dist.new(name => "x", depends => ["a"]); $c += $d.name.chars }
say $c;
END

my $proc = run $*EXECUTABLE, '-e', $src, :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $out = $proc.out.slurp(:close);
my $err = $proc.err.slurp(:close);

is $out.trim, '5', 'construction through method new(*%_) still answers right';

# The stats line exists only on mutsu; elsewhere there is nothing to pin.
my $stats = $err.lines.grep(*.contains('dispatch-entry outcomes')).head;
if $stats.defined {
    my $forward = ($stats ~~ / 'callmethodmut:user-new-forward=' (\d+) /) ?? +$0 !! 0;
    cmp-ok $forward, '>=', 3, 'warm calls take the user-new lane';
    my $user = ($stats ~~ / 'callmethodmut:user=' (\d+) /) ?? +$0 !! 0;
    cmp-ok $user, '<=', 2, 'the plan replay does not shadow the lane';
}
else {
    skip 'MUTSU_VM_STATS is mutsu-only', 2;
}
