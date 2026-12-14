use Test;

# A smartmatch against a type object asks whether the type is native (it
# accepts only itself) and whether it is a user subset (its `where` runs).
# Those answers are memoized per type name; they must follow the type
# actually named.

plan 12;

my @v = 1e0, 2e0, 3e0;
ok  (@v.all ~~ Numeric), 'every Num of the array is Numeric';
nok ((1e0, 'a').all ~~ Numeric), 'a Str element makes all() fail';
ok  ((1e0, 'a').any ~~ Str), 'any() finds the Str';

nok (5 ~~ int), 'a boxed Int is not the native int type';
ok  (int ~~ int), 'the native type object accepts itself';
nok (5e0 ~~ num64), 'a boxed Num is not num64';
ok  (5 ~~ Int), 'a boxed Int is still an Int';

subset Small of Int where * < 10;
my $calls = 0;
subset Counted of Int where { $calls++; True };
ok  (3 ~~ Small), 'a subset matches through its where';
nok (30 ~~ Small), 'and refuses a value its where rejects';
ok  (4 ~~ Counted) && (5 ~~ Counted), 'a counting subset matches twice';
is $calls, 2, 'its where ran on each match, not from a memo';

{
    use NativeCall;
    ok (size_t ~~ size_t), 'a native declaration accepts itself';
}
