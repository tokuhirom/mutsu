use v6;
use Test;

plan 16;

# A `with`/`without` whose body cannot see `$_` gets no source tag (#18274),
# so its topic variable keeps the env-free declaration lane. These pin the
# cases where the body CAN see `$_` (it must still alias the source) and the
# cases it cannot (the result must not change).

sub id($v) { $v }

sub assign-topic { my $x = 1; with $x { $_ = 5 }; $x }
is assign-topic(), 5, '`$_ = v` in a with block writes the source';

sub pass-topic { my $x = 1; with $x { id($_) }; $x }
is pass-topic(), 1, 'passing `$_` to a routine';

sub inc-topic { my $x = 1; with $x { $_++ }; $x }
is inc-topic(), 2, '`$_++` writes the source';

sub method-assign { my $x = 1; with $x { .=succ }; $x }
is method-assign(), 2, '`.=` writes the source';

sub subst-topic { my $x = 'ab'; with $x { s/a/z/ }; $x }
is subst-topic(), 'zb', '`s///` writes the source';

sub compound-topic { my $x = 1; with $x { $_ += 2 }; $x }
is compound-topic(), 3, '`$_ +=` writes the source';

sub concat-topic { my $x = 'a'; with $x { $_ ~= 'b' }; $x }
is concat-topic(), 'ab', '`$_ ~=` writes the source';

sub eval-topic { my $x = 1; with $x { EVAL('$_ = 9') }; $x }
is eval-topic(), 9, 'EVAL in the block writes the source';

sub decl-in-block { my $x = 1; with $x { my $q = 1; $_ = 4 }; $x }
is decl-in-block(), 4, 'a declaration in the block does not hide `$_ =`';

sub pointy { my $x = 'q'; my $seen; with $x -> $p { $seen = $p }; "$x $seen" }
is pointy(), 'q q', 'a pointy with block';

sub skip-undefined {
    my @r;
    for 1, Any, 3 -> $v { my $y = $v; without $y { @r.push('none'); next }; @r.push($y) }
    @r.join(',')
}
is skip-undefined(), '1,none,3', '`without $y { ...; next }` in a loop';

sub calls-only { my $x = 1; my $s = ''; with $x { $s = id($s ~ 'k') }; "$x $s" }
is calls-only(), '1 k', 'a block that only calls and assigns other variables';

sub counters { my $x = 1; my $h = 0; with $x { $h++; $h += 2; $h = $h * 2 }; "$x $h" }
is counters(), '1 6', 'increments and compound assignments of other variables';

sub modifier-call { my $x = 1; my @log; @log.push(4) with $x; "$x {@log}" }
is modifier-call(), '1 4', 'a statement-modifier `with` around a call';

sub caller-topic { CALLER::<$_> }
sub no-caller-alias { my $x = 1; with $x { dies-ok { caller-topic() }, 'CALLER::<$_> is not reachable' }; $x }
is no-caller-alias(), 1, 'a callee cannot reach the block topic';
