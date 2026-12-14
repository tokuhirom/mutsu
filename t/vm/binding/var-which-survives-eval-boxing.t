use Test;

# #22042: an EVAL'd closure over a lexical boxes it into a shared cell at run
# time. The container is the same one, so `.VAR.WHICH` taken before the EVAL
# must not change.

plan 8;

{
    my $m = 1;
    my $w = $m.VAR.WHICH;
    EVAL q[my &n = { $m }];
    ok $m.VAR.WHICH eqv $w, 'unit lexical: .VAR.WHICH survives an EVAL closure over it';
}

sub in-sub {
    my $q = 1;
    my $w = $q.VAR.WHICH;
    EVAL q[my &n = { $q }];
    $q.VAR.WHICH eqv $w;
}
ok in-sub(), 'sub lexical: .VAR.WHICH survives an EVAL closure over it';

sub written {
    my $z = 1;
    my $w = $z.VAR.WHICH;
    EVAL q[my &n = { $z = 5 }; n()];
    ($z.VAR.WHICH eqv $w, $z);
}
my ($same, $value) = written();
ok $same, '.VAR.WHICH survives an EVAL closure that writes the variable';
is $value, 5, 'the write through the EVAL closure reaches the variable';

sub from-closure {
    my $q = 1;
    my $w = $q.VAR.WHICH;
    my &n = EVAL q[-> { $q.VAR.WHICH }];
    n() eqv $w;
}
ok from-closure(), 'the EVAL closure reflects the same container';

sub two-vars {
    my $p = 1;
    my $r = 2;
    my $wp = $p.VAR.WHICH;
    my $wr = $r.VAR.WHICH;
    EVAL q[my &k = { $p + $r }];
    ($p.VAR.WHICH eqv $wp && $r.VAR.WHICH eqv $wr, $p.VAR.WHICH eqv $r.VAR.WHICH);
}
my ($kept, $merged) = two-vars();
ok $kept, 'two boxed variables each keep their identity';
nok $merged, 'two boxed variables stay distinct';

{
    my $a = 1;
    my $old = $a.VAR.WHICH;
    my $b = 2;
    $a := $b;
    nok $a.VAR.WHICH eqv $old, 'a rebind still moves the name to another container';
}
