use Test;

# A variable whose name starts with a character of three or four bytes, in an
# interpolating string: the parser cut the string inside that character (#23648).

plan 7;

my $名 = 1;
my $𝘒 = 2;
my $é = 3;
my @名 = 4, 5;
my %名 = a => 6;
sub 名() { 7 }

is "$名", '1', 'a three-byte name';
is qq/$𝘒/, '2', 'a four-byte name';
is "a$é!", 'a3!', 'a two-byte name';
is "$名 and $𝘒", '1 and 2', 'two of them';
is "@名[]", '4 5', 'an array';
is "%名<a>", '6', 'a hash';
is "&名()", '7', 'a sub';
