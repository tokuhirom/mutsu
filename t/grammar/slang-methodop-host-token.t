use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A slang's `methodop` token runs on the slang host where whitespace stands
# between a method name and a `(` (ADR-15762 slice 5): the token itself decides
# whether the parenthesized arguments are the call's.

plan 4;

use MethodopTokenSlang;

is 42.fmt ('<%d>'), '<42>', 'one space before the arguments is a method call';
is 42.fmt('<%d>'), '<42>', 'no space is one as always';

class C { method !twice ($x) { $x * 2 }; method go { self!twice (21) } }
is C.new.go, 42, 'the private method op goes through the same token';

# An EVAL string parses in the stock grammar, so the refusal is checked in a
# unit of its own.
my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e',
    'use MethodopTokenSlang; say 42.fmt  ("%d")', :out, :err;
$proc.out.slurp(:close);
ok $proc.err.slurp(:close).contains('SORRY') && $proc.exitcode != 0,
    'two spaces are not taken by the token: the unit fails to compile';
