use Test;

# rakudo looks a trait's handler up where the declaration is written: a
# `trait_mod:<is>` below it does not count (#23411).

plan 13;

sub fails-with($code, $message, $desc) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ok $err.contains($message) && $out eq '' && $proc.exitcode == 1, $desc
        or diag "out: $out\nerr: $err";
}
sub prints($code, $expected, $desc) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    is $out, $expected, $desc;
}

my $later = q[ multi trait_mod:<is>(Mu $r, :$seen!) { say "t" }; say 1];

fails-with 'sub f is seen { };' ~ $later,
    "Can't use unknown trait 'is' -> 'seen' in sub declaration", 'a sub';
fails-with 'proto sub f(|) is seen {*};' ~ $later,
    "Can't use unknown trait 'is' -> 'seen' in sub declaration", 'a proto';
fails-with 'my $x is seen = 1;' ~ $later,
    "Can't use unknown trait 'is' -> 'seen' in  variable declaration", 'a variable';
fails-with 'my $x is seen = 1;' ~ $later, '===SORRY!===', '... while compiling';
fails-with 'class A { has $.x is seen };' ~ $later,
    "Can't use unknown trait 'is' -> 'seen' in an attribute declaration", 'an attribute';
fails-with 'class A { method m is seen { } };' ~ $later,
    "Can't use unknown trait 'is' -> 'seen' in method declaration", 'a method';
fails-with 'sub f($a is seen) { };' ~ $later,
    "Can't use unknown trait 'is' -> 'seen' in a parameter declaration", 'a parameter';
fails-with 'class A is seen { };' ~ $later,
    "'A' cannot inherit from 'seen' because it is unknown", 'a class';

my $first = q[multi trait_mod:<is>(Mu $r, :$seen!) { say "t" }; ];
prints 'multi trait_mod:<is>(Routine $r, :$seen!) { say "t" }; sub f is seen { 1 }; say f',
    "t\n1\n", 'a handler above a sub';
prints $first ~ 'class A is seen { }; say A.new.^name', "t\nA\n", 'a handler above a class';
prints '{ multi trait_mod:<is>(Routine $r, :$seen!) { say "t" }; sub f is seen { 1 }; say f }',
    "t\n1\n", 'a handler of the same block';
prints 'class A { multi trait_mod:<is>(Method $r, :$seen!) { say "t" }; method m is seen { 1 } }; say A.m',
    "t\n1\n", 'a handler in the class body';
prints 'class seen { method s { "s" } }; class A is seen { };' ~ $later ~ '; say A.s',
    "1\ns\n", 'a class of that name is still a parent';
