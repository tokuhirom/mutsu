use Test;

# `%g` and `%G` follow C where rakudo prints something else (#23571,
# docs/rakudo-divergences.md C24).

plan 6;

is sprintf("%G", 1e-5), '1E-05', '%G writes an upper-case E';
is sprintf("%G", 1e30), '1E+30', '%G of a large number';
is sprintf("%g", 1000000), '1e+06', '%g switches to the exponent form at the precision';
is sprintf("%g", 100000), '100000', '... and not below it';
is sprintf("%.1g", 0.25), '0.2', '%.1g rounds half to even, as the double is exact';
is sprintf("%#g", 1), '1.00000', '%#g keeps the trailing zeros';
