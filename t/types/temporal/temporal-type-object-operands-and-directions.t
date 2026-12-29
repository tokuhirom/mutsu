use v6;
use Test;

# Dates and moments beside type objects, strings and each other (#25449).
# Every expected value is Rakudo's.

plan 12;

sub warned(&code) {
    my $warned = 0;
    my $value = do {
        CONTROL { when CX::Warn { $warned++; .resume } }
        code();
    };
    ($warned > 0, $value)
}

my $instant  = Instant.from-posix(5);
my $duration = Duration.new(90.5);
my $date     = Date.new(2020, 1, 1);

subtest 'a type object beside a Date is read as its zero' => {
    plan 6;
    is-deeply warned({ $date + Int }), (True, 58849), 'Date + Int';
    is-deeply warned({ $date - Int }), (True, 58849), 'Date - Int';
    is-deeply warned({ Int + $date }), (True, 58849), 'Int + Date';
    is-deeply warned({ $date + Duration }), (True, Duration.new(58849)), 'Date + Duration';
    is-deeply warned({ DateTime.new(5) - Duration })[1], $instant, 'DateTime - Duration';
    throws-like { $duration + Int }, X::Numeric::Uninitialized, 'a Duration refuses it';
}

subtest 'the type objects Duration and Instant as numbers' => {
    plan 4;
    is-deeply warned({ Duration.Real }), (True, Duration.new(0)), 'Duration.Real';
    is-deeply warned({ Duration.Numeric }), (True, Duration.new(0)), 'Duration.Numeric';
    is-deeply warned({ +Duration }), (True, Duration.new(0)), '+Duration';
    throws-like { quietly +Instant }, X::Cannot::New, '+Instant';
}

subtest 'an Instant beside a string is ordered by its text' => {
    plan 3;
    is-deeply $instant cmp '2024-01-01', More, 'Instant cmp Str';
    is-deeply '24' cmp $instant, Less, 'Str cmp Instant';
    is-deeply $duration cmp '24', More, 'Duration cmp Str';
}

subtest 'ranges up to a moment' => {
    plan 2;
    is-deeply (^DateTime.new(0)).max, Instant.from-posix(0), '^DateTime';
    is-deeply (^$duration).max, $duration, '^Duration';
}

subtest 'abs, mod and polymod keep the kind' => {
    plan 5;
    is-deeply abs($duration), $duration, 'abs of a Duration';
    is-deeply abs($instant), $instant, 'abs of an Instant';
    isa-ok $instant mod 7, Instant, 'Instant mod Int';
    isa-ok $duration mod 7, Duration, 'Duration mod Int';
    is-deeply $instant.polymod, ($instant,).Seq, 'Instant.polymod without a divisor';
}

subtest 'constructors' => {
    plan 6;
    isa-ok Instant.from-posix-nanos(5), Instant, 'Instant.from-posix-nanos';
    is-deeply Instant.DateTime, DateTime, 'DateTime of the type object';
    dies-ok { Instant.from-posix(NaN) }, 'no Instant of NaN';
    throws-like { Date.new(Any) }, X::Multi::NoMatch, 'Date.new(Any)';
    throws-like { DateTime.new(Int) }, X::Multi::NoMatch, 'DateTime.new(Int)';
    throws-like { DateTime.new(DateTime.new(5)) }, X::Multi::NoMatch, 'DateTime.new(DateTime)';
}

subtest 'clone needs a value' => {
    plan 3;
    throws-like { Date.clone }, X::Parameter::InvalidConcreteness, 'Date.clone';
    throws-like { DateTime.clone(:year(2023)) }, X::Parameter::InvalidConcreteness,
        'DateTime.clone(:year)';
    is $date.clone(:year(2023)), '2023-01-01', 'a value clones';
}

is Date.new('2020-12-28', formatter => { "<{.day}>" }).IO.Str, '<28>', '.IO uses the formatter';

subtest 'a long range is walked on demand' => {
    plan 2;
    is-deeply (Date.new(1, 1, 1) .. Duration.new(1e3)).head(3).map(*.Str).List,
        ('0001-01-01', '0001-01-02', '0001-01-03'), 'the first three';
    is-deeply (Date.new(1, 1, 1) .. Duration.new(1e3))[1500], Date.new(1, 1, 1) + 1500,
        'beyond the elements listed at once';
}

is-deeply ($instant ... DateTime.new(0)).head(3).List,
    ($instant, $instant + 1, $instant + 2), 'an Instant counts up towards a DateTime';

is-deeply ($duration ... $date).head(2).List,
    ($duration, Duration.new(91.5)), 'a Duration counts up towards a Date';

throws-like { (DateTime.new(0) ... Date.new(2024, 2, 29)).head(2).eager }, X::Method::NotFound,
    'a DateTime has no succ';
