use Test;

# EnumHOW.enum_from_value keys its value table by the value's Str, as rakudo
# does: Getopt::Long converts `--order 0` (an IntStr word) with
# `Order.^enum_from_value($value)`.
plan 8;

my @words = <0 1>;
is Order.^enum_from_value(@words[0]), Same, 'an IntStr word finds its value';
is Order.^enum_from_value('0'), Same, 'a Str finds its value';
is Order.^enum_from_value(0), Same, 'an Int finds its value';
is Order.^enum_from_value(-1.0), Less, 'a Rat that stringifies like the value';
is Order.^enum_from_value(0e0), Same, 'a Num that stringifies like the value';
is Order.^enum_from_value('00').raku, 'Mu', 'a different spelling finds nothing';

enum E (a => 'x', b => '1');
is E.^enum_from_value('x'), a, 'a Str-valued enum';
is E.^enum_from_value(1), b, 'an Int finds a Str value that it stringifies to';
