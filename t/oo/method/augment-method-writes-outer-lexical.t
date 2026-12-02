use Test;
use MONKEY-TYPING;

# A method added by `augment` reads and writes the declaring scope's `my`
# variables like any other method (#19795). The augment body is installed from
# its AST and compiled when called, so it reaches them by name: the declaring
# frame keeps a written variable in a shared cell, and keeps the ones the
# method only reads mirrored in its env.

plan 7;

my $n = 0;
augment class Str { method bump-it() { $n++ } }
'x'.bump-it for ^2;
is $n, 2, 'a method augmented onto Str increments the outer variable';

my $called = 0;
augment class Int { method twice-it() { $called++; self * 2 } }
is 5.twice-it, 10, 'the augmented Int method returns its value';
is $called, 1, '... and writes the outer variable';

class C19795 { }
my $v = 7;
augment class C19795 { method set() { $v = 42; $v } }
is C19795.set, 42, 'the write is visible inside the method';
is $v, 42, 'a method augmented onto a user class writes the outer variable';

sub scope() {
    my $inner = 'a';
    augment class C19795 { method append() { $inner ~= 'b' } }
    C19795.append;
    C19795.append;
    $inner;
}
is scope(), 'abb', 'an augment inside a routine writes that routine\'s variable';

my $r = 1;
augment class C19795 { method read-it() { $r } }
$r = 5;
$r++;
is C19795.read-it, 6, 'a method augmented onto a user class reads the variable\'s latest value';
