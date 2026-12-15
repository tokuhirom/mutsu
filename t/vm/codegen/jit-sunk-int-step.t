use Test;

# The JIT fuses a statement `$i++;` / `$i--;` on a proven Int local with the
# `SinkPop` after it: the slot is stepped and nothing is pushed (#8880). A step
# the narrow arm declines (an `Int` that leaves the i64 range, a slot that
# holds something else) runs both ops generically.

plan 5;

my $program = q:to/END/;
    my $i = 0;
    my $n = 0;
    while $i < 5000 { $n++; $i++; }
    say $n;
    my $d = 5000;
    $i = 0;
    while $i < 5000 { $d--; ++$i; }
    say $d;
    # Past the i64 range the generic op promotes to a big Int.
    my $big = 9223372036854775800;
    $i = 0;
    while $i < 3000 { $big++; $i++; }
    say $big;
    # A slot that starts holding a Num, then an Int.
    my $x = 0.5e0;
    $i = 0;
    while $i < 3000 { $x++; $i++; $x = 0 if $i == 1000; }
    say $x;
    END

my %on = %*ENV;
my %off = %*ENV, MUTSU_JIT => 'off';
my $a = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%on));
my $b = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%off));
my @lines = $a.out.slurp(:close).lines;
my $ae = $a.err.slurp(:close);
my $bo = $b.out.slurp(:close);
$b.err.slurp(:close);
is $ae, '', 'the program runs without an error';
is @lines[0] ~ ' ' ~ @lines[1], '5000 0', 'sunk increments and decrements step every iteration';
is @lines[2], 9223372036854775800 + 3000, 'an increment past the i64 range promotes';
is @lines[3], 2000, 'a slot that held a Num steps right once it holds an Int';
is @lines.join("\n") ~ "\n", $bo, 'the JIT and the interpreter print the same';
