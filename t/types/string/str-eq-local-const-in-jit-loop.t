use Test;

# `$local eq 'literal'` (StrEqLocalConst, ADR-18357) inside a loop hot enough
# for the JIT: its shim answers the plain-Str case and hands every other one
# to the generic op.

plan 6;

{
    my int $p = 0; my int $hits = 0;
    my $ch = ' ';
    while $p < 2000 { $hits++ if $ch eq ' ' || $ch eq "\t"; $p++ }
    is $hits, 2000, 'a plain Str slot compares in the loop';
}
{
    my int $p = 0; my int $hits = 0;
    my $ch;
    while $p < 2000 { $ch = $p %% 2 ?? 'a' !! 'b'; $hits++ if $ch ne 'a'; $p++ }
    is $hits, 1000, 'ne, with the slot changing each iteration';
}
{
    my int $p = 0; my int $hits = 0;
    my $v;
    while $p < 2000 { $v = $p %% 2 ?? 1 !! 'x'; $hits++ if $v eq '1'; $p++ }
    is $hits, 1000, 'an Int slot falls back to the generic eq (stringifies)';
}
{
    my int $p = 0; my int $hits = 0;
    my $v = IntStr.new(5, '5');
    while $p < 2000 { $hits++ if $v eq '5'; $p++ }
    is $hits, 2000, 'an allomorph slot compares by its string';
}
{
    my int $p = 0; my $seen = 0;
    my $ch = 'q';
    sub infix:<eq>($a, $b) { $seen++; True }
    while $p < 2000 { $p++ if $ch eq 'z'; }
    is $seen, 2000, 'a user infix:<eq> in scope is called in the loop';
}
{
    my int $p = 0; my int $hits = 0;
    my $ch = 'é';
    while $p < 2000 { $hits++ if $ch eq "e\x[301]"; $p++ }
    is $hits, 2000, 'graphemes compare normalized';
}
