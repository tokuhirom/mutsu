use v6;
use Test;

# `module DateTime::Extra` makes no package out of the core type DateTime.

plan 5;

module DateTime::Extra { our sub f { 1 } }
module Proxy::Extra { }
class Date::Extra { }

is DateTime.new(2026, 12, 27, 0, 0, 0).year, 2026, "DateTime.new beside a DateTime:: module";
is Date.new(2026, 12, 27).day, 27, "Date.new beside a Date:: class";
my $v = 3;
my $p := Proxy.new(FETCH => -> $ { $v }, STORE => -> $, $n { $v = $n });
$p = 4;
is $v, 4, "Proxy.new beside a Proxy:: module";
is DateTime::Extra::f(), 1, "the module's routine";

module Plain::Extra { }
dies-ok { Plain.new }, "a package that is no core type has no instances";
