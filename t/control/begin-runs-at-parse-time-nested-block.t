use v6;
use Test;

# ADR-20166: a `BEGIN` of the program nested in a routine, a block or a method
# runs at parse time when it reaches only the unit's own variables (that no
# enclosing scope shadows) and core names, through their unit-pad
# containers, as rakudo runs it when its parser reaches it. A later BEGIN of
# the same or a later statement sees what it did. Every expectation is what
# rakudo prints.

plan 11;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGINs: their output precedes it only if they ran
# at parse time.
for (
    'my @l; sub f { BEGIN @l.push(1) }; BEGIN say @l; 1 +;', "[1]\n", 'in a routine',
    'my @l; { BEGIN @l.push(2) }; BEGIN say @l; 1 +;', "[2]\n", 'in a bare block',
    'my @l; class C { method m { BEGIN @l.push(3) } }; BEGIN say @l; 1 +;', "[3]\n", 'in a method',
    'sub f { BEGIN say "nested" }; 1 +;', "nested\n", 'reaching nothing of the unit',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: the BEGIN runs at parse time";
}

my @log;
sub f { BEGIN @log.push('sub'); 1 }
class C { method m { BEGIN @log.push('method') } }
is @log[0, 1].join(','), 'sub,method', 'the unit sees what nested BEGINs did';
is f(), 1, 'the routine runs as written';

my $block = { BEGIN 42 };
is $block(), 42, 'a nested BEGIN that ends its block is the block\'s value';

sub tail-begin { BEGIN 'v' }
is tail-begin(), 'v', 'and the routine\'s';

{
    # A parameter of the routine is its own: the BEGIN stays in the prologue,
    # where it still runs.
    my %r = run-code 'sub f($p) { BEGIN say $p.raku }; say "run";';
    is %r<out>, "Any\nrun\n", 'a BEGIN reading a parameter still runs';
}

{
    # A `will begin` ahead of a nested BEGIN in the same block keeps its order
    # (roast/S04-declarations/will.t checks the full sequence).
    my %r = run-code 'my @s; { BEGIN @s.push("a"); my $b will begin { @s.push("b") }; BEGIN @s.push("c"); }; say @s.join;';
    is %r<out>, "abc\n", 'a will begin and nested BEGINs keep their order';
}

my $shadowed = 'unit';
sub shadows { my $shadowed = 'inner'; BEGIN @log.push($shadowed.raku); }
is @log[*-1], 'Any', 'an inner declaration shadows the unit variable at BEGIN time';
