use Test;

# Assigning through `$v.var` in a variable trait handler stores into the
# variable as `@a = ...` does: a typed `@`/`%` variable keeps its element
# constraint (#22153, Trait::Env t/09-basic-variable).

plan 8;

multi sub trait_mod:<is>(Variable $var, :$bools!) {
    $var.var = (True, False).map({ $_ });
}
multi sub trait_mod:<is>(Variable $var, :$pairs!) {
    $var.var = (a => 1, b => 2);
}
multi sub trait_mod:<is>(Variable $var, :$plain!) {
    $var.var = <x y>;
}

my Bool @top is bools;
is-deeply @top, Array[Bool].new(True, False), 'typed array at the top level';

sub in-sub() {
    my Bool @b is bools;
    @b;
}
is-deeply in-sub(), Array[Bool].new(True, False), 'typed array in a routine';

{
    my Int @ints is bools;
    is @ints.of, Int, 'Bool elements fit an Int array, which stays typed';
}

my Int %h is pairs;
is %h.of, Int, 'typed hash keeps its value type';
is %h<b>, 2, 'typed hash holds the assigned pairs';

sub hash-in-sub() { my Int %h2 is pairs; %h2 }
is hash-in-sub().of, Int, 'typed hash in a routine';

my @untyped is plain;
is-deeply @untyped, ['x', 'y'], 'untyped array takes the list';

throws-like { EVAL 'my Int @bad is plain;' }, X::TypeCheck,
    'a mismatched element is a type check failure';
