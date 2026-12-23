use Test;

plan 10;

# EVAL runs the compiled unit behind its own frame, so from EVAL'd mainline
# code the scope that invoked EVAL is reached at CALLER::CALLER::, and the
# first hop sees a frame with no user lexicals. A CALLER:: lookup that
# misses (unknown name, or walking past the top of the stack) yields Nil
# quietly; only a symbol that is present but not dynamic throws
# X::Caller::NotDynamic. All pinned against rakudo 2026.11, where `EVAL $s`
# has one frame fewer than `$s.EVAL` (#23341).

# depth 1 = EVAL's own frame: the invoking sub's lexicals are invisible.
sub d1() { my $z = 11; EVAL '(CALLER::<$z>).raku' }
is d1(), 'Nil', 'EVAL CALLER:: does not see the invoking scope at depth 1';

sub d2() { my $z = 11; '(CALLER::CALLER::<$z>).raku'.EVAL }
is d2(), 'Nil', '.EVAL CALLER::CALLER:: is still inside the EVAL frames';

# depth 2 reaches the sub that invoked EVAL.
sub d2-dyn() { my $*dz = 17; EVAL 'CALLER::CALLER::<$*dz>' }
is d2-dyn(), 17, 'EVAL depth 2 reaches the invoking sub (dynamic var)';

throws-like { my $z = 11; $z++; EVAL 'CALLER::CALLER::<$z>' },
    X::Caller::NotDynamic, symbol => '$z',
    'EVAL depth 2 non-dynamic lexical of the invoking scope throws';

sub d3() { my $*dz = 17; EVAL '(CALLER::CALLER::CALLER::<$*dz>).raku' }
is d3(), 'Nil', 'EVAL depth 3 walks past the invoking sub';

# EVAL invoked from mainline: same frame layout.
my $*md = 42;
is EVAL('CALLER::CALLER::<$*md>'), 42,
    'EVAL from mainline reaches mainline dynamics at depth 2';
is EVAL('(CALLER::CALLER::CALLER::<$*md>).raku'), 'Nil',
    'EVAL from mainline: depth 3 walks past the top quietly';

# Non-EVAL CALLER:: misses are quiet Nil, not errors.
sub nf-angle() { (CALLER::<$nosuchvar>).raku }
is nf-angle(), 'Nil', 'CALLER::<$x> miss yields Nil quietly';

sub nf-sigil() { ($CALLER::nosuchvar2).raku }
is nf-sigil(), 'Nil', '$CALLER::x miss yields Nil quietly';

sub nf-deep() { (CALLER::CALLER::CALLER::CALLER::CALLER::<$xx>).raku }
is nf-deep(), 'Nil', 'CALLER:: past the top of the stack yields Nil quietly';
