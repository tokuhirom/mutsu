use Test;

# A `my $x` in a block hides the outer `$x` for that block only. What the code
# after it reads and writes is the outer one (#25089).

plan 20;

# A routine of the body captures the hiding variable.
my $a = 0;
sub in-for { for 1, 2 -> $v { my $a = $v; my sub h { $a } }; $a++; $a }
is in-for(), 1, 'a for loop';
is $a, 1, 'the write reaches the outer variable';
my $b = 0;
sub in-while { my $i = 0; while $i++ < 2 { my $b = $i; my sub h { $b } }; $b }
is in-while(), 0, 'a while loop';
sub in-repeat { my $i = 0; repeat { my $b = ++$i; my sub h { $b } } while $i < 2; $b }
is in-repeat(), 0, 'a repeat loop';
my \c = 0;
sub sigilless { for 1, 2 { my \c = 8; my sub h { c } }; c }
is sigilless(), 0, 'a sigilless variable';
my $closure = { for 1, 2 -> $v { my $b = $v; my sub h { $b } }; $b };
is $closure(), 0, 'in a closure';

# The hiding declaration is the value of its block.
my $d = 4;
sub tail { my $r = do { my $d = 3 }; $d += $r }
tail;
is $d, 7, 'a do block that ends in the declaration';

# The code of an `EVAL`.
sub block-only { my $s = 4; EVAL q[$s = 6]; EVAL q[{ my $s = 3 }]; $s }
is block-only(), 6, 'a block of an EVAL leaves the outer variable alone';
sub loop-only { my $s = 4; EVAL q[$s = 6]; EVAL q[for 1 { my $s = 3 }]; $s }
is loop-only(), 6, 'so does a loop';
sub next-eval { my $s = 4; EVAL q[{ my $s = 3 }; $s = 5]; EVAL q[$s] }
is next-eval(), 5, 'the next EVAL sees what an EVAL wrote after a block';
sub twice { my $s = 4; EVAL q[{ my $s = 3 }; $s = 5]; EVAL q[{ my $s = 3 }; $s = 7]; $s }
is twice(), 7, 'two of them';
sub in-sub {
    my $s = 4;
    EVAL q[{ my $s = 3 }; $s++];
    my sub k { EVAL q[{ my $s = 3 }; $s = $s * 2] }
    k;
    $s
}
is in-sub(), 10, 'the second one in a sub';
sub nested { my $s = 4; EVAL q[EVAL '{ my $s = 3 }; $s++']; $s }
is nested(), 5, 'an EVAL in an EVAL';
sub an-array { my @s = 4; EVAL q[{ my @s = 3 }; @s.push: 5]; EVAL q[@s] }
is-deeply an-array(), [4, 5], 'an array';
sub loop-in-eval { my $s = 4; EVAL q[for 1..2 { my $s = $_ }; $s = 5]; EVAL q[$s] }
is loop-in-eval(), 5, 'after a loop in an EVAL';

# What the unit itself declares is its own.
sub own { my $s = 4; EVAL q[my $s = 7; { my $s = 3 }; $s = 5]; $s }
is own(), 4, 'the variable of the EVAL itself';
sub in-expression { my $s = 4; my $r = EVAL q[(my $s = 3) + 1]; "$r $s" }
is in-expression(), '4 4', 'one declared in an expression';

class C {
    my $s = 4;
    for 1..2 { my $s = 3; my sub h { $s } }
    $s++;
    method s { $s }
}
is C.s, 5, 'a loop in a class body';
my $e = 9;
sub modifier { my $e = $_ for 1..2; $e }
is modifier(), 2, 'the statement of a for modifier declares in its scope';
is $e, 9, 'and leaves the outer variable alone';
