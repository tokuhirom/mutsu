use Test;

# Prefix `~` on a built-in instance is its `.Str`, through the native row
# (#19520), and still honours a user `Str`/`Stringy`.

plan 11;

my $d = Duration.new(0.5);
is ~$d, '0.5', '~ on a Duration';
is "x{$d}y", 'x0.5y', 'interpolating a Duration';
is ~Date.new(2020, 1, 2), '2020-01-02', '~ on a Date';
is ~DateTime.new(2020, 1, 2, 3, 4, 5), '2020-01-02T03:04:05Z', '~ on a DateTime';
is ~v1.2.3, '1.2.3', '~ on a Version';
is (~$d for ^3).join(','), '0.5,0.5,0.5', 'repeated ~ on the same receiver';

class B { method Str { 'bstr' } }
is ~B.new, 'bstr', 'a user Str';
class C { method Stringy { 'cst' } }
is ~C.new, 'cst', 'a user Stringy';
class D is Date { method Str { 'dsub' } }
is ~D.new(2020, 1, 1), 'dsub', 'a Date subclass with its own Str';
is ~(Duration.new(1) but role { method Str { 'mix' } }), 'mix', 'a mixed-in Str';
like ~class { }.new, /^ '<anon' /, 'a plain user instance';
