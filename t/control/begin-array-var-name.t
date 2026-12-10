use Test;

# Inside a parse-time BEGIN (or a `will begin`), an array's or a hash's
# `.VAR.name` is the variable's name, as at run time (#20883).

plan 6;

my @z will begin { is $_.VAR.name, '@z', 'an array in its own will begin' };
my %w will begin { is $_.VAR.name, '%w', 'a hash in its own will begin' };

my @q;
BEGIN { given @q { is .VAR.name, '@q', 'an array the BEGIN reaches' } }

my %h;
BEGIN { given %h { is .VAR.name, '%h', 'a hash the BEGIN reaches' } }

sub nested {
    my @inner;
    BEGIN { given @inner { is .VAR.name, '@inner', "an array of the BEGIN's scope" } }
}

my @r;
given @r { is .VAR.name, '@r', 'the run names it the same' }
