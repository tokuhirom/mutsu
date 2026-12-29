use Test;

# The routines behind `+` and `-` count days on a Date, as the operators do.

my $date = Date.new('2024-02-28');
is &[+]($date, 2), '2024-03-01', '&[+] of a date and a number';
is &[+](2, $date), '2024-03-01', '&[+] of a number and a date';
is &[-]($date, 28), '2024-01-31', '&[-]';
is &[-](Date.new('2024-03-01'), $date), 2, 'the days between two dates';
is infix:<+>(1, $date), '2024-02-29', 'infix:<+>';
is (1, 1, $date).reduce(&[+]), '2024-03-01', 'reduce';
is ($date, 1, 1).produce(&[+]).join(' '), '2024-02-28 2024-02-29 2024-03-01', 'produce';

my @a = 'a'..'e';
is @a.elems, 5, 'the elements';
is (NaN..1).tail(2).elems, 0, 'a range from NaN has no tail';
is (NaN..1).end, -1, 'nor an end';

done-testing;
