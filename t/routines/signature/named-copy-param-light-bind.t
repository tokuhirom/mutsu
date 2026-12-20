use Test;

# A named `$` scalar `is copy` parameter binds on the light named-call plan:
# it is writable, its type constraint checks stores into it, and it holds the
# argument's value (a `$` copy of an Array is that same Array).

plan 18;

sub a(:$k is copy = Whatever) { $k = 5 if $k ~~ Whatever; $k }
sub b(:$k is copy) { $k.push(9) if $k ~~ Array; $k }
sub c(Int :$k is copy = 1) { $k++; $k }
sub d(Int :$k is copy) { $k = "x"; $k }
sub e(:$k is copy) { $k = 3; $k }
sub f($x, :$k is copy = $x) { $k = $k * 2; $k }

for ^2 {
    is a(), 5, "constant default, then assigned (pass $_)";
    is a(:k(7)), 7, "supplied value (pass $_)";
    my @arr = 1, 2;
    is b(:k(@arr)).raku, '$[1, 2, 9]', "a \$ copy holds the Array (pass $_)";
    is @arr.raku, '[1, 2, 9]', "the caller's Array is that Array (pass $_)";
    my $s = 4;
    is e(:k($s)), 3, "assigning the copy (pass $_)";
    is $s, 4, "the caller's scalar is untouched (pass $_)";
    is c() ~ ' ' ~ c(:k(10)), '2 11', "typed copy increments (pass $_)";
    is f(3) ~ ' ' ~ f(3, :k(5)), '6 10', "default from an earlier positional (pass $_)";
}
is b().raku, 'Any', 'an omitted copy binds its type object';
throws-like { d(:k(1)) }, X::TypeCheck::Assignment, 'a typed copy checks stores';
