use Test;

# The traits of a renamed named parameter belong to the variable it binds (#23370).
plan 4;

class A {
    method c(:p(:$prop) is copy) { $prop = $prop + 1; $prop }
    method r(:p(:$prop)) { $prop = 9; $prop }
}
is A.c(p => 1), 2, 'is copy, by the first name';
is A.c(prop => 1), 2, 'is copy, by the second name';
is A.c(p => 1), 2, 'again';
dies-ok { A.r(p => 1) }, 'a plain rename is read-only';
