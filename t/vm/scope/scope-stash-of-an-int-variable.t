use v6.e.PREVIEW;
use Test;

# Two places where Rakudo dies and mutsu does what the same code does elsewhere
# (docs/rakudo-divergences.md C27 and C28, #23597).

plan 5;

if $*RAKU.compiler.name eq 'rakudo' {
    skip-rest 'Rakudo refuses these';
    exit;
}

my %h;
%h{"a"; "b"; "c"} = 1;
%h{"z"; "b"; "c"} = 2;
%h{*; "b"; "c"} = 999 xx 2;
is-deeply %h, %(a => {b => {c => 999}}, z => {b => {c => 999}}),
    'an assignment through * in the first dimension of a hash';

my int $d = 3;
is MY::<$d>, 3, 'MY:: reads a native variable';
{
    is OUTER::<$d>, 3, 'OUTER:: too';
    OUTER::<$d> = 5;
}
is $d, 5, 'and writes it';
MY::<$d> = 7;
is $d, 7, 'as MY:: does';
