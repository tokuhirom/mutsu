use v6;
use Test;

# A lazily pulled gather that suspends at a `take` inside a `while`/`loop`
# nested in a `for` body resumes inside that inner loop; the `for` must not
# advance to its next element and skip the rest of the inner loop (#21698).

plan 5;

my @r = lazy gather for ^2 -> $o { my $i = 0; while $i < 2 { take "$o$i"; $i++ } };
is @r[^4].join(' '), '00 01 10 11', 'while nested in an int-range for';

my @s = lazy gather for <a b> -> $o { my $i = 0; while $i < 2 { take "$o$i"; $i++ } };
is @s[^4].join(' '), 'a0 a1 b0 b1', 'while nested in a list for';

my $x = 0;
my @t = lazy gather for ^3 { loop { take $x; $x++; last } };
is @t[^3].join(' '), '0 1 2', 'statements after the take in a loop body run';
is $x, 2, 'the counter advanced';

# Math::Sequences' A246655 (prime powers).
my @primes = (2..*).grep(*.is-prime);
my @pp = lazy gather for @primes -> $p {
    state @p;
    @p.push: [((1..*).map: { $p ** $^power }), 0];
    loop {
        my $next = min(@p, :by({ $^entry[0][$^entry[1]] }));
        my $value = $next[0][$next[1]];
        take $value;
        $next[1]++;
        last if $value == $p;
    }
}
is @pp[^12].join(' '), '2 3 4 5 7 8 9 11 13 16 17 19', 'prime powers over a lazy for';
