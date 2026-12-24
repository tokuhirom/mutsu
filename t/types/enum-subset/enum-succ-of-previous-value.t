use Test;

# An enum variant without a value takes the .succ of the one before it.

plan 11;

enum S1 (s1 => "az", "s2", "s3");
is-deeply (s2.value, s3.value), ("ba", "bb"), 'a string carries';
enum S2 (t1 => "Zz", "t2");
is t2.value, "AAa", 'and grows';
enum S3 (u1 => "x9", "u2");
is u2.value, "y0", 'letters and digits';
is-deeply S1("bb"), s3, 'found by its value';
enum R (r1 => 1.5, "r2", "r3");
is-deeply (r2.value, r3.value), (2.5, 3.5), 'a Rat';
is-deeply R(2.5), r2, 'found by its value';
enum N (n1 => 1e0, "n2");
is-deeply n2.value, 2e0, 'a Num';
enum B (b1 => 9223372036854775807, "b2");
is-deeply b2.value, 9223372036854775808, 'past 64 bits';
enum D (d1 => Date.new("2020-02-29"), "d2");
is d2.value, '2020-03-01', 'an object with .succ';
sub f { my enum L (l1 => "z", "l2"); l2.value }
is f(), "aa", 'in a routine';
throws-like 'enum X (x1 => (1, 2), "x2")', Exception, 'a value without .succ', message => /succ/;
