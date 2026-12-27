use Test;

# A `my method` that is called where it is declared.

plan 2;

my @log;
my method m() { @log.push: self }(1);
is-deeply @log, [1], 'as a statement';
is (my method n() { self + 1 }(4)), 5, 'and in an expression';
