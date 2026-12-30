use Test;

# `<`, `<=`, `>`, `>=`, `==`, `!=`, `<=>`, `-` and `+` on Date, DateTime,
# Instant and Duration.

my $d1 = Date.new(2024, 2, 28);
my $d2 = Date.new(2024, 3, 1);

sub orders($name, $less, $more) {
    subtest $name => {
        ok $less < $more, '<';
        nok $more < $less, 'not <';
        nok $less < $less, 'not < itself';
        ok $less <= $more, '<=';
        ok $less <= $less, '<= itself';
        ok $more > $less, '>';
        nok $less > $more, 'not >';
        ok $more >= $less, '>=';
        nok $less >= $more, 'not >=';
        ok $less == $less, '==';
        nok $less == $more, 'not ==';
        ok $less != $more, '!=';
        is $less <=> $more, Less, '<=> Less';
        is $more <=> $less, More, '<=> More';
        is $less <=> $less, Same, '<=> Same';
    }
}

orders 'Date', $d1, $d2;
orders 'Date before the common era', Date.new(-5, 1, 1), Date.new(-4, 1, 1);
orders 'DateTime', DateTime.new('2024-02-28T10:00:00Z'), DateTime.new('2024-02-28T10:00:00.5Z');
orders 'DateTime in two time zones',
    DateTime.new('2024-02-28T10:00:00+09:00'), DateTime.new('2024-02-28T02:00:00Z');
orders 'DateTime a microsecond apart, far from now',
    DateTime.new('+30000-01-01T00:00:00Z'), DateTime.new('+30000-01-01T00:00:00.000001Z');
orders 'DateTime at a leap second',
    DateTime.new('2016-12-31T23:59:60Z'), DateTime.new('2017-01-01T00:00:00Z');
orders 'Instant', Instant.from-posix(5), Instant.from-posix(5.5);
orders 'Instant a nanosecond apart, far from now',
    Instant.from-posix(2 ** 40), Instant.from-posix(2 ** 40 + 1 / 1_000_000_000);
orders 'Duration', Duration.new(1.5), Duration.new(2);
orders 'Duration below a number', Duration.new(-1), 0;
orders 'Duration above a number', 1.5, Duration.new(2);
orders 'Duration and a Num', Duration.new(1), 1.25e0;

# A Duration is compared as a Num.
my $long = Duration.new(2 ** 40);
ok $long == Duration.new(2 ** 40 + 1 / 1_000_000_000), 'two Durations equal as Nums';
nok Duration.new(NaN) < $long, 'NaN is not less';
nok Duration.new(NaN) > $long, 'nor more';
nok Duration.new(NaN) == Duration.new(NaN), 'nor equal to itself';
ok Duration.new(Inf) > $long, 'Inf is more';
ok $long < Duration.new(Inf), 'than any other';

is $d2 - $d1, 2, 'Date - Date';
isa-ok $d2 - $d1, Int, 'which is an Int';
is $d1 + 2, $d2, 'Date + Int';
is 2 + $d1, $d2, 'Int + Date';
is $d2 - 2, $d1, 'Date - Int';
is $d1 - -2, $d2, 'Date - a negative Int';
is $d1 - $d2, -2, 'an earlier Date minus a later one';

my $i = Instant.from-posix(10);
isa-ok $i - Instant.from-posix(4), Duration, 'Instant - Instant';
is $i - Instant.from-posix(4), 6, 'of so many seconds';
isa-ok $i + 5, Instant, 'Instant + Int';
is ($i + 5).to-posix[0], 15, 'is later';
is ($i - 2.5).to-posix[0], 7.5, 'Instant - Rat';
is ($i + Duration.new(3)).to-posix[0], 13, 'Instant + Duration';
is (Duration.new(3) + $i).to-posix[0], 13, 'Duration + Instant';
isa-ok Duration.new(3) + Duration.new(4), Duration, 'Duration + Duration';
is Duration.new(3) - Duration.new(4), -1, 'Duration - Duration';
is Duration.new(3) + 1.5, 4.5, 'Duration + Rat';
isa-ok 5 - Duration.new(3), Num, 'Int - Duration';
throws-like { $i - Inf }, Exception, 'Instant - Inf';
throws-like { Duration.new(3) + NaN }, Exception, 'Duration + NaN';
throws-like { $i + $i }, Exception, 'Instant + Instant', message => /'no meaning'/;

my $dt = DateTime.new('2024-02-28T10:00:00Z');
is $dt - DateTime.new('2024-02-28T09:59:00Z'), 60, 'DateTime - DateTime';
is $dt + Duration.new(60), DateTime.new('2024-02-28T10:01:00Z'), 'DateTime + Duration';
is $dt - Duration.new(60), DateTime.new('2024-02-28T09:59:00Z'), 'DateTime - Duration';
isa-ok $dt + 60, Instant, 'DateTime + Int';

# Operands in a container, in a junction, and from a routine.
my @dates = $d2, $d1;
is @dates.sort(* <=> *)[0], $d1, 'elements';
ok $d1 < any($d1, $d2), 'a junction on the right';
ok all($d1, $d2) >= $d1, 'a junction on the left';
sub given-back(\d) is rw { d }
ok given-back($d1) < given-back($d2), 'a container answered by a routine';
is given-back($d2) - given-back($d1), 2, 'and its difference';

# Objects that are not exactly one of these.
class Holiday is Date { method label { 'x' } }
my $h = Holiday.new(2024, 3, 1);
ok $d1 < $h, 'a subclass';
ok $h == $d2, 'equals a Date';
isa-ok $h + 1, Holiday, 'and stays one when moved';
ok ($d1 but role { method label { 'y' } }) < $d2, 'a role mixed in';

{
    multi sub infix:<<<>>(Date:D $a, Date:D $b) { 'mine' }
    is $d1 < $d2, 'mine', 'a candidate of the program for Dates';
    is 1 < 2, True, 'leaves numbers alone';
}
{
    multi sub infix:<->(Date:D $a, Date:D $b) { 'gap' }
    is $d2 - $d1, 'gap', 'the same for -';
}
is $d2 - $d1, 2, 'only in its scope';

{
    my class Duration { has $.value = 7; method Numeric { 3 }; method Bridge { 3e0 } }
    ok +Duration.new < 4, 'a class of the program named Duration';
    nok Duration.new.value < 4, 'whose value is its own';
    is +Duration.new, 3, 'is asked for its number';
}

done-testing;
