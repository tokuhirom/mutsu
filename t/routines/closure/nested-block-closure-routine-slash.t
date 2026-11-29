use Test;

# A block's `$/` and `$!` are its lexical scope's (the routine it is written
# in), however deeply blocks nest. A closure created inside a block that the
# routine calls captured the program scope's `$/` instead, because the capture
# took a volatile name from the chain's program-scope tail ahead of the block's
# own capture (#19536, EEL 0.3's `[ ... ]` group patterns).

plan 6;

class N { method materialize(*@a) { @a } }

class C {
    has $.v = 'A';
    method m() {
        $/ = self;
        N.materialize({ $/.v }, { N.materialize({ $/.v }) }())
    }
}

# The program scope binds a `$/` of its own.
"mainline" ~~ /main/;

my @r = C.new.m;
is @r[0](), 'A', 'a block written in the method reads its $/';
is @r[1][0](), 'A', 'a block created inside a called block reads the method\'s $/';
is ~$/, 'main', 'the program scope keeps its own $/';

sub s($v) {
    $/ = $v;
    my $outer = { -> { $/ } }();
    $outer
}
is s(42)(), 42, 'a sub\'s $/ reaches a pointy block made inside a called block';

sub e() {
    try die 'inner';
    { -> { $! } }()
}
try die 'program';
like e()().message, /inner/, '$! follows the same rule';

sub unset() {
    { -> { $/ } }()
}
nok unset()().defined, 'a routine that never set $/ does not hand out the program scope\'s';
