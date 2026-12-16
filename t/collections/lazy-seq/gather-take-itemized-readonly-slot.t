use Test;

# A store into a gathered slot that a plain `take` filled with an itemized
# value is refused as a readonly variable (X::AdHoc), as in Rakudo; a
# `take-rw` of a variable stays writable (#22281).

plan 6;

sub store-error(\s) {
    my $r = 'stored';
    try { s[0] = 99; CATCH { default { $r = .^name ~ '|' ~ .message } } }
    $r
}

my $ro = 'X::AdHoc|Cannot assign to a readonly variable or a value';
is store-error(gather { take $(1, 2, 3) }), $ro, 'itemized List';
is store-error(gather { take $[1, 2] }), $ro, 'itemized Array';
is store-error(gather { take $(1) }), $ro, 'itemized Int';
is store-error(gather { take ${ a => 1 } }), $ro, 'itemized Hash';
like store-error(gather { take 1 }), /^ 'X::Assignment::RO|'/, 'a bare value is still immutable';

my $t = gather { take-rw my $ = 1 };
$t[0] = 5;
is $t[0], 5, 'take-rw of a variable stays writable';
