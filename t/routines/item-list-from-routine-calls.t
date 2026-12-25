use Test;

# A `$` variable or parameter that holds a list is one item when a routine
# returns it, on every call and not only on the first (#23829).

plan 18;

sub tail      { my $l = (1, 2, 3); $l }
sub returned  { my $l = (1, 2, 3); return $l }
sub assigned  { my $l; $l = (1, 2, 3); $l }
sub parameter($l) { $l }
class C { method tail { my $l = (1, 2, 3); $l } }

sub elems-of(&source) { my @v = source(); @v.elems }

for 1..3 -> $call {
    is elems-of(&tail), 1, "the last statement, call $call";
    is elems-of(&returned), 1, "return, call $call";
    is elems-of(&assigned), 1, "a later assignment, call $call";
    is elems-of({ parameter((1, 2, 3)) }), 1, "a parameter, call $call";
    is elems-of({ C.tail }), 1, "a method, call $call";
}

sub calls-directly { my @v = tail(); @v.elems }
is calls-directly(), 1, "a named call, call $_" for 1..3;
