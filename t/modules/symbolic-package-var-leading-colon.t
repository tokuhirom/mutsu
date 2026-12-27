use v6;
use Test;

# `$::y::z` is looked up as `$::("y::z")` is: the variable where there is one,
# else the Failure "No such symbol" (#24869).
plan 21;

module Shelf {
    our $n = 4;
    our @list = 1, 2;
    our %map = a => 1;
    our sub seven { 7 }
    our sub read { $::Shelf::n }
}

is $::Shelf::n, 4, 'a scalar';
$::Shelf::n = 5;
is $Shelf::n, 5, 'a store';
$::Shelf::n++;
is Shelf::read(), 6, 'an increment, read inside the package';
is "$::Shelf::n!", '6!', 'interpolation';
is-deeply @::Shelf::list, [1, 2], 'an array';
@::Shelf::list.push(3);
is @Shelf::list.elems, 3, 'a method that changes the array';
is %::Shelf::map<a>, 1, 'a hash';
is &::Shelf::seven(), 7, 'a routine';

isa-ok $::Shelf::missing, Failure, 'a missing scalar';
nok $::Shelf::missing.defined, 'it is not defined';
is $::Shelf::missing // 3, 3, '//';
throws-like { ~$::Shelf::missing }, X::NoSuchSymbol, symbol => '$missing', 'used as a string';
throws-like { $::Shelf::missing = 5 }, X::NoSuchSymbol, 'a store into a missing scalar';
throws-like { @::Shelf::missing.elems }, X::NoSuchSymbol, 'a missing array';
throws-like { %::Shelf::missing<a> }, X::NoSuchSymbol, 'a missing hash';
throws-like { &::Shelf::missing() }, X::NoSuchSymbol, 'a missing routine';

my $top = 3;
my @tops = 1, 2;
is-deeply (:$::top), ('::top' => 3), ':$::x keeps the :: in its key';
is-deeply (:@::Shelf::list), ('::Shelf::list' => [1, 2, 3]), ':@::Pkg::x';
is "@::tops[] @::tops[1]", '1 2 2', 'an array in a string';
is "%::Shelf::map<a> @::Shelf::list.elems()", '1 3', 'variables of a package in a string';
is "a@::tops", 'a@::tops', 'without a postfix it is text';
