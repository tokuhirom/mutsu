use Test;

# A Range steps by `.succ` while the value is not after its end by `cmp`,
# whatever its ends are; one whose start has no `.succ` refuses to iterate.

plan 35;

my $day = Date.new('2020-01-01');
is ($day..*).head(3).join(' '), '2020-01-01 2020-01-02 2020-01-03', 'Dates without an end';
is ($day^..*).head(2).join(' '), '2020-01-02 2020-01-03', 'after an excluded start';
is ($day..'2020-01-03').elems, 3, 'a Date up to a Str';
is ($day..^'2020-01-03').join(' '), '2020-01-01 2020-01-02', 'an excluded Str end';
is ($day..Date.new('2020-01-03')).elems, 3, 'two Dates, as before';
{
    my @seen;
    for $day..* { @seen.push(~$_); last if @seen == 2 }
    is-deeply @seen, ['2020-01-01', '2020-01-02'], 'a loop over Dates without an end';
}

is ('a'.IO..'c'.IO).map(*.Str).join(' '), 'a b c', 'two paths';
is ('a'.IO..'c').elems, 3, 'a path up to a Str';
is (Duration.new(1)..Duration.new(3)).map(*.Int).join(' '), '1 2 3', 'two Durations';
{
    my $now = now;
    is-deeply ($now..$now).list, ($now,), 'one Instant';
}
{
    class Level {
        has $.n;
        method succ { Level.new(n => $!n + 1) }
        method Str { "L$!n" }
    }
    is (Level.new(n => 1)..Level.new(n => 3)).map(*.n).join(' '), '1 2 3', 'objects with .succ';
    is (Level.new(n => 1)..*).head(2).map(*.n).join(' '), '1 2', 'without an end';
}
{
    class Amount does Real { method Bridge { 3 } }
    is [1..Amount.new].elems, 3, 'an object that does Real, in an array';
}

throws-like { (Any..Any).list }, X::Range::CannotIterate, 'Any..Any', min => Any;
throws-like { (v1..v3).elems }, X::Range::CannotIterate, 'two Versions';
throws-like { (DateTime.new(2020)..DateTime.new(2021)).list }, X::Range::CannotIterate,
    'two DateTimes';
throws-like { for Cool..Cool { } }, X::Range::CannotIterate, 'in a loop';
throws-like { my @a = Any..Any }, X::Range::CannotIterate, 'in an assignment';
throws-like { [Any..Any] }, X::Range::CannotIterate, 'in an array';
throws-like { |(Any..Any), 1 }, X::Range::CannotIterate, 'as a Slip';
throws-like { ~(v1..v3) }, X::Range::CannotIterate, 'as a string';
throws-like { (v1..*).head(2).List }, X::Range::CannotIterate, 'without an end';
throws-like { (Any..Any).tree }, X::Range::CannotIterate, '.tree';

quietly {
    is-deeply (Str..Str).list, (Str,), 'Str..Str is one Str';
    is (Str..Str).elems, 1, 'and has one element';
    is (Str..^Str).elems, 0, 'or none, when the end is excluded';
    is (1..Any).elems, 0, 'a number is after Any';
    dies-ok { (Str..'b').elems }, 'a type object has no successor';
}

is (Any..Any).raku, 'Any..Any', '.raku of such a range';
ok (Any..Any).Bool, '.Bool';
is-deeply (v1..v3).bounds, (v1, v3), '.bounds';
is (v1..v3).min, v1, '.min';

{
    my $r = (1..*).reverse;
    isa-ok $r, Failure, '.reverse of a range without an end';
    isa-ok $r.exception, X::Cannot::Lazy, 'fails with X::Cannot::Lazy';
    $r.so;
    is (1..3).reverse.join(' '), '3 2 1', '.reverse of a range with an end';
}
