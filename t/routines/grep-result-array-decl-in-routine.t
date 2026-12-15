use Test;

# `my @e = @a.grep(...)` in a routine that also holds a closure literal
# stores the grep's values on the env-free declaration lane: the result
# owns its values and never writes back into the source (#22291).

plan 6;

sub copies() {
    my @a = 1..10;
    my @e = @a.grep(* > 5);
    @e[0] = 100;
    @e.push(7);
    (@a.join(','), @e.join(','))
}
my ($src, $res) = copies();
is $src, '1,2,3,4,5,6,7,8,9,10', 'source untouched by writes to the grep copy';
is $res, '100,7,8,9,10,7', 'the copy holds the matched values';

sub source-write-after() {
    my @a = 1..6;
    my @e = @a.grep({ $_ %% 2 });
    @a[1] = 42;
    @e.join(',')
}
is source-write-after(), '2,4,6', 'a later source write does not reach the copy';

sub writeback-still-aliases() {
    my @a = 1..5;
    $_ *= 10 for @a.grep(* > 3);
    @a.join(',')
}
is writeback-still-aliases(), '1,2,3,40,50', 'a for over a grep still writes back';

sub shared-seq() {
    my @a = 1..5;
    my $s = @a.grep(* > 3);
    my @e = $s;
    @e.elems
}
is shared-seq(), 1, 'an itemized grep Seq is one element';

sub elems-of-big() {
    my @arr = 1..10000;
    my @e = @arr.grep(* > 5000);
    @e.elems
}
is elems-of-big(), 5000, 'large grep result stored in full';
