use Test;

# A plain-scalar slot whose declaration spells a plain builtin type bakes that
# text into the code, and its stores read it instead of the frame's type
# record (#14702). Every store must still check exactly what the declaration
# said, and the poison rules (a second declaration, a trait, a `:=` rebind, a
# run-time name lookup) fall back to the record.

plan 14;

sub assign-int { my Int $x = 1; $x = 2; $x }
is assign-int(), 2, 'a typed store keeps the value';

sub assign-str-to-int { my Int $x = 1; $x = "s" }
throws-like { assign-str-to-int() }, X::TypeCheck::Assignment,
    'a typed store still refuses the wrong type';

sub native-loop { my int $i = 0; $i++ for ^5; $i }
is native-loop(), 5, 'a native int slot increments';

sub native-nil { my int $i = 1; $i = Nil }
throws-like { native-nil() }, Exception, message => /'Cannot unbox'/,
    'a native slot still refuses Nil';

sub str-append { my Str $s = "a"; for ^3 { $s ~= $_ }; $s }
is str-append(), 'a012', 'a Str slot appends';

my $outer = "outer";
sub shadow { $outer = "s2"; if True { my Int $outer = 3; $outer = 4 }; $outer }
is shadow(), 's2', 'a free variable of the same name is not the typed slot';

sub siblings {
    my @r;
    { my Int $p = 1; $p = 2; @r.push: $p }
    { my Int $p = 3; @r.push: $p }
    @r
}
is-deeply siblings(), [2, 3], 'sibling blocks declaring the same typed name';

{ sub a {}; my int $pos = 5; is $pos, 5, 'first sibling block with a routine' }
{ sub a {}; my int $pos = 6; is $pos, 6, 'second sibling block with a routine' }

sub sibling-mismatch { { my Int $q = 1 }; { my Int $q = "x" } }
throws-like { sibling-mismatch() }, X::TypeCheck::Assignment,
    'a second typed declaration still checks its initializer';

sub with-default { my Int $d is default(7) = 1; $d = Nil; $d }
is with-default(), 7, 'a trait keeps the slot out of the bake';

sub rebound { my Int $r = 1; my Int $o = 5; $r := $o; $o = 6; $r }
is rebound(), 6, 'a := rebind follows the bound container';

sub via-eval { my Int $e = 1; EVAL q[$e = 2]; $e }
is via-eval(), 2, 'an EVAL store into the slot';

sub via-eval-bad { my Int $e = 1; EVAL q[$e = "x"] }
throws-like { via-eval-bad() }, X::TypeCheck::Assignment,
    'an EVAL store still checks the constraint';
