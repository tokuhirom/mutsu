use Test;

# A sequence towards an object ends at the element the object accepts, and
# steps with `.succ` or `.pred` when no step is written.

plan 17;

my $first = Date.new(2016, 2, 27);
my $last  = Date.new(2016, 3, 1);

is ($first ... $last).join(' '), '2016-02-27 2016-02-28 2016-02-29 2016-03-01', 'dates upwards';
is ($last ... $first).join(' '), '2016-03-01 2016-02-29 2016-02-28 2016-02-27', 'dates downwards';
is ($first ...^ $last).join(' '), '2016-02-27 2016-02-28 2016-02-29', 'without the end';
is ($first, *.succ ... $last).elems, 4, 'a written step';
is ($first, *.succ ...^ $last).elems, 3, 'a written step, without the end';
is ($first, $first + 1 ... $last).join(' '), '2016-02-27 2016-02-28 2016-02-29 2016-03-01', 'two seeds';
is ($first, * + 2 ... Date.new(2016, 3, 2)).elems, 3, 'a step of two days';

my $start = DateTime.new(0);
is ($start, *.later(:1day) ... $start.later(:3days)).elems, 4, 'DateTime';
is (Instant.from-posix(0), * + 1 ... Instant.from-posix(3)).elems, 4, 'Instant';

class Step {
    has $.v;
    method succ { Step.new(v => $!v + 1) }
    method pred { Step.new(v => $!v - 1) }
    method ACCEPTS($other) { $other.v == $!v }
    method Str { "s$!v" }
}
is (Step.new(v => 1), *.succ ... Step.new(v => 3)).join(' '), 's1 s2 s3', 'a class with its own ACCEPTS';
is (Step.new(v => 1) ... Step.new(v => 3)).join(' '), 's1 s2 s3', '... with no step';
is (Step.new(v => 3) ... Step.new(v => 1)).join(' '), 's3 s2 s1', '... downwards';

# ---- a range of dates with a formatter ----

my $dotted = Date.new(2016, 2, 28, formatter => { "<{.yyyy-mm-dd}>" });
is ~($dotted .. $dotted + 2), '<2016-02-28> <2016-02-29> <2016-03-01>', 'the string of a range uses the formatter';
is ($dotted .. $dotted + 1).Str, '<2016-02-28> <2016-02-29>', '... Str too';
is "{$dotted .. $dotted + 1}", '<2016-02-28> <2016-02-29>', '... and an interpolated one';

# ---- a method that needs a date, on the type object ----

throws-like { Date.first-date-in-month }, X::Parameter::InvalidConcreteness, 'Date.first-date-in-month';
throws-like { DateTime.utc }, X::Parameter::InvalidConcreteness, 'DateTime.utc';
