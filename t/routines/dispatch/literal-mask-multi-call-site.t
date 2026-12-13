use Test;

# ADR-21711 E1: a call's literal/native argument mask travels with the call
# as a parameter. A declared native argument picks the native candidate, a
# literal the boxed one, also through a proto's `{*}` re-dispatch, and the
# mask of an enclosing call does not reach a call made inside its body.

plan 9;

multi g(int $x) { "int" }
multi g(Int $x) { "Int" }

my int $n = 3;
is g($n), "int", "a declared native argument picks the native candidate";
is g(7), "Int", "a literal argument picks the boxed candidate";

sub f(int $a) { (7,).map(&g).join(",") }
is f($n), "Int", "a call in the callee's body does not see the caller's mask";

proto p(|) {*}
multi p(int $x) { "p-int" }
multi p(Int $x) { "p-Int" }
is p($n), "p-int", "{*} re-dispatch keeps a native argument native";
is p(7), "p-Int", "{*} re-dispatch keeps a literal boxed";

sub r($v) { p($v) }
is r(7), "p-Int", "a proto reached from a callee's body ranks its own call";

my num $q = 2.5e0;
is floor($q).^name, "Num", "floor of a declared native num stays Num";
is floor(2.5e0).^name, "Int", "floor of a literal Num is an Int";

multi h(int $x) { "h-int " ~ nextsame() }
multi h(Int $x) { "h-Int" }
is h($n), "h-Int", "nextsame after a native candidate";
