use Test;
use lib 't/lib-subscript-family-gate';

# A user `postcircumfix:<[ ]>` family whose candidates all take a nominal type a
# plain list is not (`Mat:D $m`) leaves `@a[$i]` on a plain Array or List to
# CORE without running the multi resolution on every read (#21074). The
# candidates still answer for their own type, and a family that can take a list
# (`List:D`, narrowed by a `where`) still sees every list subscript.

plan 9;

{
    use SubscriptGateMat;
    my @a = 10, 20, 30;
    my $l = (1, 2, 3);
    my $sum = 0;
    $sum += @a[$_ % 3] for ^30;
    is $sum, 600, 'a plain Array read in a loop is CORE';
    is $l[1], 2, 'a plain List read is CORE';
    is $[7, 8][1], 8, 'an itemized Array read is CORE';
    is Mat.new(v => <a b c>)[2], 'mat:c', 'the candidate answers for its own type';
    is module-read(@a, 2), 30, 'a read inside the module that declares the family';
    my Int @t = 4, 5;
    is @t[1], 5, 'a typed array read';
}

{
    use SubscriptGateAny;
    my @a = ^200;
    is @a[150], 'far', 'a List candidate still takes a plain Array';
    is @a[5], 5, 'and declines by its where clause';
    is (^200).List[101], 'far', 'and takes a List';
}
