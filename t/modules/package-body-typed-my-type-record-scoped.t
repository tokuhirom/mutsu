use v6;
use Test;

# A package body's typed `my` keeps its type record to itself: leaving the
# body must not hand the record to a same-named variable of another scope
# (#22103).

plan 4;

package A { my $p = 1; our $l = BEGIN { $p } };
package B { my Int $p = 1; BEGIN { $p }; our $seen = $p }
is $B::seen, 1, 'the typed declaration after a value-form BEGIN binds its value';
ok $A::l === Any, 'the value-form BEGIN saw the static Any';

package C { my Int $q = 2 }
my $q = 'str';
is $q, 'str', 'an untyped namesake after the package takes any value';

my Str $r = 'a';
package D { my Int $r = 3 }
$r = 'b';
is $r, 'b', 'an outer typed namesake keeps its own type';
