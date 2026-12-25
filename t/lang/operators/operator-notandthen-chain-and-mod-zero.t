use Test;

# Operators that gave a wrong value without an error (#24060).

plan 22;

{
    my @seen;
    my sub t($x) { @seen.push($x); $x }
    my @got = (t(Any) notandthen t(0) notandthen t(Int) notandthen t(5));
    is @got.elems, 0, 'the first defined value ends a notandthen chain with Empty';
    is @seen.elems, 2, 'and what follows it is not worked out';
    @seen = ();
    is (t(Any) notandthen t(Int) notandthen t(5)), 5, 'the last value answers when nothing before it is defined';
    is @seen.elems, 3, 'after all of them';
    is (Any notandthen Int notandthen .^name), 'Int', 'each undefined value is the topic of the next';
    my @grouped = ((Any notandthen 0) notandthen 5);
    is @grouped.elems, 0, 'a chain in parentheses';
    is ((Any notandthen Int) notandthen 5), 5, 'an undefined value of a chain in parentheses';
}
{
    my $alive = False;
    throws-like { my $x = 5 mod 0; $alive = True }, X::Numeric::DivideByZero, 'mod by zero throws at once';
    nok $alive, 'nothing after it runs';
    my int ($a, $b) = 5, 0;
    throws-like { my $x = $a mod $b; $alive = True }, X::Numeric::DivideByZero, 'with native integers';
    lives-ok { my $x = 5 % 0; $x.defined }, '% by zero is still a Failure';
    is (-7 mod 3, 7 mod 2.5, 7.5 mod 2), (2, -0.5, 1.5), 'mod of other numbers';
}
{
    nok 30 ~~ "30.0", 'an Int matches a Str as a string';
    nok 30 ~~ "0x1e", 'and no other way to write it';
    ok 30 ~~ "30", 'its own digits';
    ok "30.0" ~~ 30, 'a Str matches an Int as a number';
}
for <div multiplicative mod multiplicative x replication-x xx replication-xx cmp structural> -> $op, $kind {
    throws-like { EVAL "5 !$op 3" }, X::Syntax::CannotMeta,
        message => "Cannot negate $op because $kind operators are not iffy enough", "!$op";
}
{
    my $path = "x".IO;
    ok $path.IO === $path, 'a path is its own .IO';
}
