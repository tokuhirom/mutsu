use Test;

plan 11;

is pi.base(2), '11.00100100001111110110101010', 'binary default precision';
is pi.base(3), '10.0102110122220102', 'ternary default precision';
is pi.base(8), '3.11037553', 'octal default precision';
is pi.base(10), '3.14159265', 'decimal default precision';
is pi.base(16), '3.243F6B', 'hexadecimal default precision rounds the last digit';
is pi.base(36), '3.53I5A', 'base-36 default precision';
is pi.base(16, *), '3.243F6B', 'Whatever asks for the Num default';
is pi.base(16, Nil), '3.243F6B', 'an undefined digits argument asks for the default';
is 1.5e0.base(16), '1.8', 'a terminating expansion stops early';
is pi.base(16, 9), '3.243F6A888', 'explicit precision is used';
is (3/1024).base(16, *), '0.00C', 'Whatever still asks for all rational digits';
