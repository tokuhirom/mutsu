use Test;

# `temp $*X` after a block that declared its own `$*X` means the variable in
# scope, not the one of the block that is gone.

plan 6;

my $*A = 5;
{ my $*A = 6 }
{
    temp $*A = 7;
    is $*A, 7, 'the value in the block';
}
is $*A, 5, 'the value after it';

sub tolerance() { $*TOLERANCE }
my $before = tolerance;
{ my $*TOLERANCE = 1 }
{
    temp $*TOLERANCE = 2;
    is tolerance, 2, 'a variable of the process in the block';
}
is tolerance, $before, 'and after it';

{ my $*OUT = $*ERR }
{ temp $*OUT = $*OUT }
ok $*OUT.defined, '$*OUT is still there';

sub show() {
    { my $*B = 1 }
    { temp $*B = 2 }
    $*B
}
my $*B = 3;
is show, 3, 'the variable of a caller';
