use Test;

# What a Complex number with an imaginary part is refused with where a Real is
# needed (#23906).

plan 9;

sub message(&code) { try { code().so }; $!.message }

my $c = 1 + 2i;
like message({ $c <=> 1 }), /'Complex is not numerically orderable'/, '<=>';
like message({ $c < 1 }), /'Cannot convert 1+2i to Real: imaginary part not zero'/, '<';
like message({ 1 >= $c }), /'Cannot convert 1+2i to Real: imaginary part not zero'/, '>=';
like message({ $c.rand }), /'Cannot convert 1+2i to Num: imaginary part not zero'/, '.rand';
like message({ $c.Int }), /'Cannot convert 1+2i to Int: imaginary part not zero'/, '.Int';
like message({ <1+2i>.Int }), /'Cannot convert 1+2i to Int: imaginary part not zero'/, '.Int of a ComplexStr';
like message({ $c.chr }), /'imaginary part not zero'/, '.chr';
is (3 + 0i).Int, 3, 'without an imaginary part it is an Int';
ok (3 + 0i) < 4, 'and compares';
