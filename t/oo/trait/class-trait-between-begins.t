use Test;

# A class whose `is NAME` goes to `trait_mod:<is>` runs it where the class
# stands among the BEGINs of the unit (#23411).

plan 2;

my $handler = 'multi trait_mod:<is>(Mu:U $r, :$zork!) { say "t ", $r.^name }; ';
for 'zork', 'zork("x")' -> $trait {
    my $code = $handler ~ 'BEGIN say "b1"; class A is ' ~ $trait ~ ' { }; BEGIN say "b2"; say "run"';
    my $proc = run $*EXECUTABLE, '-e', $code, :out;
    is $proc.out.slurp(:close), "b1\nt A\nb2\nrun\n", "is $trait";
}
