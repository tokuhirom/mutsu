use Test;

# After a nested block that declares a variable of its own, the name is the
# outer variable again, also where the code around the block is compiled apart
# from the scope that declares it.

plan 18;

my $v = 1;
my \t = 'outer';
is EVAL('{ my $v = 2 }; $v'), 1, 'a scalar in an EVAL';
is EVAL('{ my @v = 2 }; $v'), 1, 'another sigil in an EVAL';
is EVAL('{ my \t = 2 }; t'), 'outer', 'a sigilless variable in an EVAL';
is EVAL('sub f { { my $v = 2 }; $v }; f()'), 1, 'a routine in an EVAL';
EVAL('{ my $v = 2 }; $v = 5');
is $v, 5, 'an assignment in an EVAL writes the outer variable';

my @got;
class C {
    my $s = 1;
    my \u = 2;
    constant K = 3;
    { my $s = 10; my \u = 20; constant K = 30; @got.push: $s, u, K }
    @got.push: $s, u, K;
    method s { $s }
    method u { u }
    method k { K }
}
is-deeply @got[^3], (10, 20, 30), 'the block of a class body has its own';
is-deeply @got[3..5], (1, 2, 3), 'the statement after it sees those of the body';
is C.s, 1, 'a method: a scalar';
is C.u, 2, 'a method: a sigilless variable';
is C.k, 3, 'a method: a constant';
is C::K, 30, 'the package holds the constant that ran last';

class D {
    my constant K = 'body';
    if True { my constant K = 'block' }
    method k { K }
}
is D.k, 'body', 'a my constant';

# The statement of `STATEMENT for LIST` is no block: what it declares stays.
my $w = 9;
sub g { my $w = $_ for 1; $w }
is g(), 1, 'the statement of a for modifier declares in the scope around it';
is EVAL('my $w = $_ for 1; $w'), 1, 'and so it does in an EVAL';
is $w, 9, 'the outer variable is untouched';

# The code of an `EVAL` writes a variable around the call, also through a sub.
sub in-eval {
    my $s = 4;
    EVAL q[{ my $s = 3 }; $s++; my sub g { { my $s = 8 }; $s++ }; g];
    $s
}
is in-eval(), 6, 'an EVAL writes the outer variable after a block hid it';
sub in-eval-of-sub {
    my $s = 4;
    my sub k { EVAL q[{ my $s = 3 }; $s = $s * 2] }
    k;
    $s
}
is in-eval-of-sub(), 8, 'also one of the sub around the calling one';

# What only the code of the `EVAL` declares is a variable of its own.
is EVAL(q[my @c; for 1..2 { my $q = $_; my sub h { $q }; @c.push: { h } }; @c.map({ $_() }).join(' ')]),
    '1 2', 'each iteration in an EVAL has its own variable';
