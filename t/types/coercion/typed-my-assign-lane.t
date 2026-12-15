# A store into a scalar declared with a builtin value type (`my Int $i`)
# takes the plain store lane when the value is exactly that type. Every other
# value -- a wrong type, Nil, a big Int, an allomorph, a subclass -- must be
# checked, coerced or reset as the typed store does, and a subset must keep
# its own check.
use Test;
plan 13;
sub f() {
    my Int $i = 0;
    my Str $s = "a";
    my Num $n = 0e0;
    my Bool $b = False;
    for ^300 { $i = $i + 1; $s = $s.substr(0, 1) ~ "b"; $n = $n + 1e0; $b = !$b }
    is-deeply $i, 300, 'Int store';
    is-deeply $s, "ab", 'Str store';
    is-deeply $n, 300e0, 'Num store';
    is-deeply $b, False, 'Bool store';
    throws-like { $i = "x" }, X::TypeCheck::Assignment, 'a Str into an Int slot still dies';
    throws-like { $s = 1 }, X::TypeCheck::Assignment, 'an Int into a Str slot still dies';
    $i = Nil;
    is-deeply $i, Int, 'Nil resets an Int slot to its type object';
    $i = 2**70;
    is-deeply $i, 2**70, 'a big Int';
    $s = IntStr.new(1, "1");
    is-deeply $s, IntStr.new(1, "1"), 'an allomorph into a Str slot';
    $i = True;
    is-deeply $i, True, 'a Bool into an Int slot';
}
f();
subset Small of Int where * < 10;
sub g() {
    my Small $x = 1;
    for ^300 { $x = 5 }
    is $x, 5, 'a subset slot';
    throws-like { $x = 50 }, X::TypeCheck::Assignment, 'a subset check still runs';
}
g();

my Int $d is default(7) = 1;
for ^300 { $d = 2 }
$d = Nil;
is $d, 7, 'Nil restores an is default value';
