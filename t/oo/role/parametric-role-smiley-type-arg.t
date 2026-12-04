use Test;

# A definiteness smiley narrows a parametric role's type argument: `R[Int:D]`
# and `R[Int:U]` are `R[Int]`, but `R[Int]` is not `R[Int:D]` (#20251).

plan 6;

role R[::T] { }

ok (1 but R[Int:D]) ~~ R[Int], 'R[Int:D] is an R[Int]';
ok (1 but R[Int:U]) ~~ R[Int], 'R[Int:U] is an R[Int]';
ok (1 but R[Int:D]) ~~ R[Int:D], 'R[Int:D] is an R[Int:D]';
nok (1 but R[Int]) ~~ R[Int:D], 'R[Int] is not an R[Int:D]';
nok (1 but R[Int:U]) ~~ R[Int:D], 'R[Int:U] is not an R[Int:D]';
ok (1 but R[Int:D]) ~~ R[Cool], 'the smiley-stripped type still subtypes its parents';
