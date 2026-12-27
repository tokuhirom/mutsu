use v6;
use Test;

# A Failure that a core routine or operator answers knows the place that made
# it: the report's first frame is there, not where the Failure was used.

plan 14;

sub first-frame($failure) {
    $failure.backtrace.grep({ (.file // '').ends-with('.t') }).first.line
}
sub thrown-line(&code) {
    CATCH { default { return .backtrace.grep({ (.file // '').ends-with('.t') }).first.line } }
    code();
    Nil
}

my $line;

sub to-int { $line = $?LINE; "x".Int }
is first-frame(to-int()), $line, 'a method on a literal';

sub divide($n) {
    my $r = 5 div $n; $line = $?LINE;
    $r
}
is first-frame(divide(0)), $line, 'div by zero, held in a variable first';

sub modulo($n) { $line = $?LINE; 5 % $n }
is first-frame(modulo(0)), $line, '% by zero';

sub empty-pop { $line = $?LINE; [].pop }
is first-frame(empty-pop()), $line, 'pop of an empty array';

sub no-file { $line = $?LINE; "/nosuch/file".IO.open }
is first-frame(no-file()), $line, 'opening a file that is not there';

class Holder {
    has $.text = 'x';
    method number {
        my $r = $!text.Int; $line = $?LINE;
        $r
    }
}
is first-frame(Holder.new.number), $line, 'made in a method';

is thrown-line({ to-int() + 1 }), $line, 'an operator that uses the Failure throws it from its origin';
is thrown-line({ my $v = to-int(); $v.so; $v.throw }), $line, '... and so does .throw of a handled one';

is to-int().backtrace.grep({ (.file // '').ends-with('.t') }).first.subname, 'to-int',
    'the first frame names the routine';

# The same in code that has run often enough to be compiled further.
my $kept;
for 1..400 {
    $kept = divide($_ == 400 ?? 0 !! 1);
}
is first-frame($kept), $line, 'div by zero in a routine called in a hot loop';

for 1..400 {
    $kept = Holder.new.number;
}
is first-frame($kept), $line, 'a method called in a hot loop';

my $x;
for 1..400 {
    $x = 5;
    my $y = $x div ($_ == 400 ?? 0 !! 1); $line = $?LINE;
    my $q = 1;
    $x = $y;
    $q = 2;
}
is first-frame($x), $line, 'div in the body of a hot loop';

for 1..400 {
    $x = 5;
    my $y = $x % ($_ == 400 ?? 0 !! 1); $line = $?LINE;
    my $q = 1;
    $x = $y;
    $q = 2;
}
is first-frame($x), $line, '% in the body of a hot loop';

my @failures = (^3).map: { "x$_".Int }; $line = $?LINE;
is @failures.map(&first-frame).unique.join(','), $line, 'each element made by a map block';
