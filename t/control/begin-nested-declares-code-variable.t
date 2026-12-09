use v6;
use Test;

# ADR-20414: a bare `BEGIN my &f = EXPR` in a block or a routine runs when
# the parse reaches it and declares `&f` in that block, as `BEGIN my $x = EXPR`
# does. Every expectation is what rakudo prints.

plan 10;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after it: a later BEGIN's output precedes it only if the
# declaring one ran at parse time too.
is run-code('{ BEGIN my &f = { $_ * 2 }; BEGIN say "parse"; 1 +; }'), "parse\n",
    'a nested declaring BEGIN of a code variable runs at parse time';

{
    BEGIN my &f = { $_ * 2 };
    is f(3), 6, 'the block calls the declared block';
    is &f.^name, 'Block', 'which is a Block';
}

{
    BEGIN my &m = sub (Int $a --> Int) { $a * 3 };
    is m(2), 6, 'a declared sub';
    is &m.signature.raku, ':(Int $a --> Int)', 'keeps its signature';
}

sub g { BEGIN my &h = -> $x { $x + 1 }; h(1) }
is g(), 2, 'a routine calls a pointy block it declared';
is g(), 2, 'on every call';

for 1..2 {
    BEGIN my &p = { "p$_" };
    is p($_), "p$_", "a loop body calls it ($_)";
}

# A closure it leaves that captures a unit variable sees the variable the
# program writes.
my $u = 1;
{
    BEGIN my &c = { ($u // 'undef') ~ $_ };
    $u = 5;
    is c(3), '53', 'a captured unit variable is the program\'s';
}
