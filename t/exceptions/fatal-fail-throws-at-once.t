use Test;

# `fail` in code compiled under `use fatal` throws like `die` (#23524).

plan 9;

{
    use fatal;
    sub f { fail 'a' }
    throws-like { f() // 3 }, X::AdHoc, message => 'a', '// does not see a Failure';
    throws-like { f().so }, X::AdHoc, message => 'a', '.so';
    throws-like { if f() { } else { } }, X::AdHoc, message => 'a', 'a condition';
    throws-like { with f() { } else { } }, X::AdHoc, message => 'a', 'with';
}

sub plain { fail 'b' }
{
    use fatal;
    is (plain() // 3), 3, 'a Failure made elsewhere is still answered by //';
}

sub in-branch { if 1 { use fatal; fail 'c' }; 4 }
is (in-branch() // 3), 3, 'the pragma of an inner branch leaves the routine its Failure';

sub in-block { { use fatal; my $r = fail 'd' }; 4 }
is (in-block() // 3), 3, 'and so does that of an inner block';

sub no-pragma { fail 'e' }
is (no-pragma() // 3), 3, 'fail without the pragma';

sub in-try { my $x = try { fail 'f' }; $!.message }
is in-try(), 'f', 'fail in a try';
