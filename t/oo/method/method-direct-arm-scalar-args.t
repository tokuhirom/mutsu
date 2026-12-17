use Test;

# #22468: a kernel method called in a hot loop with a plain Int, Num or Str
# argument takes the JIT site arm's direct path. The answer must be the
# ordinary call's for every argument, including one whose type differs from
# the one the site was recorded with, an allomorph, and a value the
# parameter's type refuses.

plan 10;

class P {
    has $.x;
    method sh($d)        { $.x + $d }
    method cat($s)       { $!x ~ $s }
    method typed(Int $d) { $!x * $d }
}

my $p = P.new(x => 3);

{
    my $t = 0;
    my $sum = 0;
    my int $i = 0;
    while $i < 1000 { $t = $p.sh(1); $sum = $sum + $t; $i = $i + 1 }
    is $t, 4, 'an Int literal argument';
    is $sum, 4000, 'every iteration';
}

{
    my $t;
    my int $i = 0;
    while $i < 500 { $t = $p.sh(0.5e0); $i = $i + 1 }
    is $t, 3.5e0, 'a Num literal argument';
    $i = 0;
    while $i < 500 { $t = $p.cat('y'); $i = $i + 1 }
    is $t, '3y', 'a Str literal argument';
}

{
    my @args = 1, 2.5e0, 'z', <7>, 1/2;
    my @got;
    for ^200 {
        @got = ();
        for @args -> $a { @got.push: $p.sh($a) }
    }
    is "@got[0] @got[1]", '4 5.5', 'Int then Num at one site';
    dies-ok { $p.sh('z') }, 'a Str that does not numify still dies';
    is @got[3], 10, 'an allomorph argument';
    is @got[4], 3.5, 'a Rat argument';
}

{
    my $t;
    my int $i = 0;
    while $i < 500 { $t = $p.typed(2); $i = $i + 1 }
    is $t, 6, 'a typed parameter';
    dies-ok { $p.typed('2') }, 'the type check still refuses a Str';
}
