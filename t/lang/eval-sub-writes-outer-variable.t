use Test;

# A sub, method or class declared in an EVAL writes the variables of the code
# around the EVAL (#23880).
plan 16;

is (do { my @GOT; my $o; EVAL 'sub s { $o = 5 }; s()'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o = 1; EVAL 'sub s { $o++ }; s(); s()'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"3"｣;
is (do { my @GOT; my @o; EVAL 'sub s { @o = 5,6 }; s()'; @GOT.push: (@o).gist; @GOT.join("|") }).raku,
    Q｢"[5 6]"｣;
is (do { my @GOT; my @o; EVAL 'sub s { @o.push(1) }; s()'; @GOT.push: (@o).gist; @GOT.join("|") }).raku,
    Q｢"[1]"｣;
is (do { my @GOT; my $o; EVAL 'my sub s { $o = 5 }; s()'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o; EVAL '{ sub s { $o = 5 }; s() }'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o; EVAL 'sub s { sub q { $o = 5 }; q() }; s()'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o; my &g = EVAL 'sub s { $o++ }'; g(); g(); @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"2"｣;
is (do { my @GOT; my $o; my &g = EVAL 'sub { $o++ }'; g(); g(); @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"2"｣;
is (do { my @GOT; my $o=0; EVAL 'class A12 { method m { $o = 5 } }; A12.m'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o=0; EVAL 'sub s($v is rw) { $v = 5 }; s($o)'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o=0; my &c = { EVAL 'sub s { $o = 5 }; s()' }; c(); @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o=0; EVAL 'multi s(Int) { $o = 5 }; s(1)'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o=0; EVAL 'sub s { $o = 5 }; EVAL q[s()]'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"5"｣;
is (do { my @GOT; my $o=0; EVAL 'sub s { $o ~= "x" }; s()'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"0x"｣;
is (do { my @GOT; my $o=0; EVAL 'sub s { ($o, my $z) = 3, 4 }; s()'; @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"3"｣;
