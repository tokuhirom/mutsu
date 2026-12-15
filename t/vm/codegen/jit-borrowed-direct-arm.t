use Test;

# A borrowed method call (ADR-19599 D1) whose site has a JIT kernel arm takes
# the arm's direct path on the borrowed operands (#8880). Every answer must be
# the one the generic site path gives: the same program runs with the JIT on
# and off, and the arm must step aside when the receiver's class changes, a
# method is added at run time, or an argument is of another class.

plan 6;

my $program = q:to/END/;
    class P { has $.v; method m() { $!v + 1 }; method add(P $q) { $!v + $q.v } }
    class Q is P { method m() { $.v * 10 } }
    class R { has $.v; method m() { 'r' } }
    my $p = P.new(v => 3);
    my $q = P.new(v => 4);
    my $t;
    my $sum = 0;
    my $i = 0;
    while $i < 3000 {
        $t = $p.m();
        $sum += $t;
        $t = $p.add($q);
        $sum += $t;
        $i++;
    }
    say $sum;
    # The receiver changes class: a subclass with its own `m`, then an
    # unrelated class.
    my @seen;
    my $o = P.new(v => 1);
    $i = 0;
    while $i < 3000 {
        $o = Q.new(v => 2) if $i == 1000;
        $o = R.new(v => 2) if $i == 2000;
        $t = $o.m();
        @seen.push($t) if $i %% 500;
        $i++;
    }
    say @seen.join(',');
    # A method added at run time moves the registry generation.
    my $added = 0;
    $i = 0;
    while $i < 3000 {
        P.^add_method('m2', method () { 7 }) if $i == 1500;
        $t = $p.m();
        $added += $t;
        $i++;
    }
    say $added;
    say $p.m2;
    END

my %on = %*ENV;
my %off = %*ENV, MUTSU_JIT => 'off';
my $a = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%on));
my $b = run($*EXECUTABLE, '-e', $program, :out, :err, :env(%off));
my $ao = $a.out.slurp(:close);
my $ae = $a.err.slurp(:close);
my $bo = $b.out.slurp(:close);
$b.err.slurp(:close);
is $a.exitcode, 0, 'the program runs with the JIT on';
is $ae, '', 'without an error';
my @lines = $ao.lines;
is @lines[0], 3000 * (4 + 7), 'a kernel and a kernel with an argument answer every call';
is @lines[1], '2,2,20,20,r,r', 'a receiver of another class takes the generic path';
is @lines[2] ~ ' ' ~ @lines[3], (3000 * 4) ~ ' 7', 'a method added mid-loop leaves the answers right';
is $ao, $bo, 'the JIT and the interpreter print the same';
