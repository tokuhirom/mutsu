use Test;
use nqp;

# A method of a plain scalar called from a typed nqp routine is answered
# without recording the routines around it; what looks at them later still
# finds them.
plan 6;

sub number(str $text, int $from) {
    my $result := nqp::substr($text, $from).Numeric;
    nqp::istype($result, Failure) ?? "bad at $from" !! $result
}

sub number-or-die(str $text, int $from) {
    my $result := nqp::substr($text, $from).Numeric;
    nqp::istype($result, Failure)
        ?? (die "no number at $from")
        !! $result
}

sub outer(str $text, int $from) { my $got := number-or-die($text, $from); $got }

is number('x1.5e1', 1), 15e0, 'a number with an exponent';
is number('x2.25', 1), 2.25, 'a decimal fraction';
is number('xabc', 1), 'bad at 1', 'a text that is no number is a Failure';
is (number('x' ~ $_, 1) for ^300).sum, 44850, 'the call answers from its memo';

{
    outer('xabc', 1);
    CATCH {
        default {
            is .message, 'no number at 1', 'the routine dies after the call';
            my @names = .backtrace.map(*.subname).grep(*.chars);
            is @names.grep('number-or-die' | 'outer').List, <number-or-die outer>,
                'the backtrace names both routines';
        }
    }
}
