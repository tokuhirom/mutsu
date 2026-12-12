use Test;

# A user subclass of Proc::Async that overrides a built-in method re-dispatches
# to the built-in one: through `nextcallee`, `callsame`, and the method object
# `^find_method` hands out (#21492, Proc::Async::Timeout). Expected answers are
# rakudo 2026.11's.

plan 5;

my $m = Proc::Async.^find_method('start');
is (await $m(Proc::Async.new('true'))).exitcode, 0,
    'the built-in method object of Proc::Async.start is callable';

my @seen;
class P2 is Proc::Async {
    method start(|c) { my &n = nextcallee; @seen.push: 'sub'; n(self, |c) }
}
is (await P2.new('true').start).exitcode, 0, 'nextcallee from an override reaches the built-in start';
is-deeply @seen, ['sub'], '... after the override ran once';

class P3 is Proc::Async { method start(|c) { callsame } }
is (await P3.new('true').start).exitcode, 0, 'callsame from an override reaches the built-in start';

class P4 is Proc::Async { method start(|c) { nextsame } }
is (await P4.new('false').start).exitcode, 1, 'nextsame does too, with the exit code of the command';
