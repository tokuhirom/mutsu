use Test;

plan 4;

# `^add_multi_method` on an enum declared in the same BEGIN block: the enum
# has no method table yet, and the call used to die with
# "Unknown class for add_multi_method" (OEIS::Keywords adds an ACCEPTS
# candidate to its keyword enum this way).
BEGIN {
    enum Kw « :base(1) aa bb cc »;
    Kw.^add_multi_method("ACCEPTS",
        anon method (Kw:D: Str:D $s) { self.key eq $s });
    Kw.^compose;
}

pass 'the BEGIN block adding the candidate compiled';
ok bb ~~ bb, 'enum value still smartmatches itself';
ok bb ~~ Kw, 'enum value still smartmatches its type';
is aa.value, 2, ':base(1) numbering is kept';

