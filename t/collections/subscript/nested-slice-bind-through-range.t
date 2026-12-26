use Test;

# A bind through a range below another subscript binds each element the range
# names. It bound nothing.
plan 4;

my @a = [1, 2, 3],;
@a[0][1..2] := (8, 9);
is @a[0].gist, '[1 8 9]', 'below an array element';

my %h = a => [1, 2, 3];
%h<a>[0..1] := (8, 9);
is %h<a>.gist, '[8 9 3]', 'below a hash element';

my @b = [[1, 2], [3, 4]],;
@b[0][1][^2] := (8, 9);
is @b[0][1].gist, '[8 9]', 'below two subscripts, end excluded';
is @b[0][0].gist, '[1 2]', '... and only there';
