use Test;

# A `return` in a block made by another block leaves the routine both are
# written in, and a backtrace names the inner block by the outer one.

plan 16;

sub nested() { my &b = { my &c = { return 5 }; c(); 8 }; b(); 9 }
is nested(), 5, 'a block in a block' for ^2;
sub params() { my &b = -> $x { my &c = -> $y { return $x + $y }; c(1); 8 }; b(3); 9 }
is params(), 4, 'with parameters' for ^2;
sub mapped() { my &b = -> $x { (1, 2, 3).map({ return $_ * $x if $_ == 2 }).eager; 8 }; b(3); 9 }
is mapped(), 6, 'handed to `.map`' for ^2;
class K { method m() { my &b = -> $x { (1, 2, 3).first({ return $_ * $x if $_ == 2 }); 8 }; b(4); 9 } }
is K.m, 8, 'in a method' for ^2;
sub made() { my &mk = -> $x { -> $y { return $x * $y } }; my &r = mk(3); r(5); 9 }
is made(), 15, 'a block that is the value of a block' for ^2;
sub inner(&c) { c(); 7 }
sub recurse($n) {
    my &b = -> $x { inner({ return $x }); 8 };
    $n ?? recurse($n - 1) + b($n) !! 0
}
is recurse(3), 3, 'the innermost call of a recursive routine' for ^2;

sub own-names(&code) {
    my $text = '';
    {
        code();
        CATCH { default { $text = .backtrace.Str } }
    }
    $text.lines.map({ .subst(/^ \s+ in \s /, '').subst(/ \s+ at \s .* /, '').trim })
        .grep(none('sub own-names')).head(3).join(', ')
}
sub f(&c) { c() }
sub twice { f { f { die 'x' } } }
is own-names(&twice), 'block, sub f, sub twice', 'the lines of a block in a block' for ^2;
sub kept { my &o = -> $x { f { die $x } }; o('x') }
is own-names(&kept), 'block, sub kept, block <unit>', 'of one kept in a variable' for ^2;
