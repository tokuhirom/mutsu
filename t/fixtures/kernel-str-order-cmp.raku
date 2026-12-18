# `lt` / `gt` / `le` / `ge` between Str variables in loops (the fused
# StrCmpLocals op), the shape of Raku++'s streq kernel. The caller runs this
# with kernels on and off and reads the `MUTSU_VM_STATS` loop-kernel line.
my $a = "delta";
my $b = "delt" ~ "a";
my $z = "zeta";
my $e = "é";
my $c = 0;
for 1..4000 { $c++ if $a eq $b; $c-- if $a lt $b; }
say "eq-lt $c";
my ($lt, $gt, $le, $ge) = 0, 0, 0, 0;
for 1..4000 {
    $lt++ if $a lt $z;
    $gt++ if $a gt $z;
    $le++ if $a le $b;
    $ge++ if $z ge $a;
}
say "order $lt $gt $le $ge";
my $n = 0;
for 1..4000 { $n++ if $e gt $z; $n++ if $a lt $e }
say "non-ascii $n";
