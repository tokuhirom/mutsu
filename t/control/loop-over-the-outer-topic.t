use Test;

# `for $_ { ... }` runs its block on the enclosing `$_` itself, so an assignment
# in the block reaches it (#24108).

plan 18;

$_ = 3; for $_ { $_ = 7 };        is $_, 7, 'an assignment';
$_ = 3; for $_ { $_++ };          is $_, 4, 'an increment';
$_ = 3; $_ = 7 for $_;            is $_, 7, 'as a statement modifier';
$_ = "a"; for $_ { .=uc };        is $_, 'A', 'a mutating method call';
$_ = "a"; for $_ { s/a/b/ };      is $_, 'b', 'a substitution';
$_ = [1, 2]; for $_ { $_ = 7 };   is $_, 7, 'an array in $_ is one item';
$_ = 3; for $_ { $_ = 7; last };  is $_, 7, 'left with last';
$_ = 3; try for $_ { $_ = 7; die "x" }; is $_, 7, 'left with an exception';
$_ = 3; for $_ { for $_ { $_ = 7 } };   is $_, 7, 'two loops deep';
$_ = 3; for $_ { for 1, 2 { my $x = $_ }; $_++ }; is $_, 4, 'after an inner loop';
$_ = 3; for $_ { $_ := 9 };       is $_, 3, 'a binding stays in the block';
{
    my &c;
    $_ = 3; for $_ { &c = { $^x; $_ }; $_ = 7 }
    is c(0), 7, 'a closure sees the assignment';
}
sub in-routine { $_ = 3; for $_ { $_ = 7 }; $_ }
is in-routine(), 7, 'in a routine';
sub copied($_ is copy) { for $_ { $_ = 7 }; $_ }
is copied(3), 7, 'over an `is copy` parameter';

throws-like { for 1 { for $_ { $_ = 7 } } }, X::AdHoc, message => /immutable/, 'over a literal';
throws-like { given 1 { $_ = 7 for $_ } }, X::AdHoc, message => /immutable/, 'and as a modifier';
sub fixed($_) { for $_ { $_ = 7 } }
dies-ok { fixed(3) }, 'over a read-only parameter';
sub typed(Int $_ is copy) { for $_ { $_ = "a" } }
throws-like { typed(3) }, X::TypeCheck::Assignment, 'and the declared type is checked';
