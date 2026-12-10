use Test;

# Inside a parse-time BEGIN (or a `will begin`), an array's or a hash's
# `.VAR.name` is the variable's name, as at run time (#20883).

plan 6;

my ($z, $w, $q, $h, $inner);

my @z will begin { $z = $_.VAR.name };
is $z, '@z', 'an array in its own will begin';

my %w will begin { $w = $_.VAR.name };
is $w, '%w', 'a hash in its own will begin';

my @q;
BEGIN { given @q { $q = .VAR.name } }
is $q, '@q', 'an array the BEGIN reaches';

my %h;
BEGIN { given %h { $h = .VAR.name } }
is $h, '%h', 'a hash the BEGIN reaches';

sub nested {
    my @inner;
    BEGIN { given @inner { $inner = .VAR.name } }
}
is $inner, '@inner', "an array of the BEGIN's scope";

my @r;
given @r { is .VAR.name, '@r', 'the run names it the same' }
