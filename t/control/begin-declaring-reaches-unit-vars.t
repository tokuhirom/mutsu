use v6;
use Test;

# ADR-20414 (#20166): a bare `BEGIN my ... = EXPR` that ran at parse time binds
# the unit variables it reached to the containers it ran against. A closure it
# declares therefore sees what the program later writes to them. This works at
# the top level and in a block or a routine. Every expectation is what rakudo
# prints.

plan 15;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# Top level.
my $u = 1;
BEGIN my &c = { ($u // 'undef') ~ $_ };
is $u, 1, 'the variable keeps the value its declaration gives';
$u = 5;
is c(3), '53', 'a closure a declaring BEGIN left sees the program\'s write';

my $v = 1;
my $w = 2;
BEGIN my &sum = { $v + $w };
$v = 10;
$w = 20;
is sum(), 30, 'every unit variable it reached is the program\'s';

my @a = 1, 2;
BEGIN my &count = { @a.elems };
@a.push(3);
is count(), 3, 'so is an array';

my $s = 'a';
BEGIN my %h = x => { $s };
$s = 'b';
is %h<x>(), 'b', 'a closure held in a declared hash';

my $t = 1;
BEGIN my $code = { $t };
$t = 3;
is $code(), 3, 'a closure held in a declared scalar';

# Nested scopes.
# A nested declaring BEGIN that ran at parse time leaves only its
# declaration in its block: a later nested BEGIN still writes the unit's
# variables at BEGIN time.
{ BEGIN my $first = 1; }
my $later = 1;
my &late-f;
sub late-g { BEGIN &late-f = { $later } }
$later = 10;
is late-f(), 10, 'a nested BEGIN after a nested declaring one still runs at BEGIN time';
is run-code('{ BEGIN my $d = 1 }; my $r = 1; sub g { BEGIN say "parse" }; 1 +;'), "parse\n",
    'and at parse time';

my $n = 1;
{
    BEGIN my &d = { $n };
    $n = 6;
    is d(), 6, 'a block\'s declaring BEGIN';
}

my $r = 1;
my @l = 1, 2;
sub g { BEGIN my &h = -> $x { $x + $r + @l.elems }; h(1) }
$r = 10;
is g(), 13, 'a routine\'s declaring BEGIN, over a scalar and an array';
@l.push(3);
is g(), 14, '... on every call';

sub never-called { BEGIN my &k = { $r }; k() }
is $r, 10, 'one in a routine that never runs leaves the variable alone';

# It runs at parse time, and later BEGINs still do.
is run-code('my $u = 1; BEGIN my &c = { $u }; BEGIN say "parse"; 1 +;'), "parse\n",
    'a BEGIN after a top-level one still runs at parse time';
is run-code('my $u = 1; { BEGIN my &c = { $u }; BEGIN say "parse" }; 1 +;'), "parse\n",
    'so does one after a nested one';
is run-code('my $u; BEGIN $u = 2; BEGIN my &c = { $u }; BEGIN say c(); $u = 7; say c()'),
    "2\n7\n", 'it reaches what an earlier BEGIN left, and the program\'s writes';
