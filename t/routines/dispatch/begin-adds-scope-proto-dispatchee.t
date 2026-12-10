use Test;

# A nested BEGIN that adds a dispatchee to a `proto` of its scope runs at
# parse time: the dispatchee lands in the declaration's static prototype, and
# each entry of the scope registers the proto with it (ADR-20879 R1).

plan 5;

my ($ran, $called);
sub changes-multi {
    proto sub ad(|) {*}
    multi sub ad(Int) { 'int' }
    BEGIN { &ad.add_dispatchee(sub (Str $) { 'str' }); $ran = 'parse' }
    ad('x') ~ ad(1)
}
is $ran, 'parse', 'the BEGIN ran at parse time';
is changes-multi() ~ ' ' ~ changes-multi(), 'strint strint',
    'each entry of the scope gets the added dispatchee';

sub two-begins {
    proto sub tb(|) {*}
    multi sub tb(Int) { 'i' }
    BEGIN &tb.add_dispatchee(sub (Str $) { 's' });
    BEGIN &tb.add_dispatchee(sub (Rat $) { 'r' });
    tb('x') ~ tb(1) ~ tb(1.5)
}
is two-begins(), 'sir', 'a second BEGIN adds to the proto the first one changed';

sub calls-added {
    proto sub ca(|) {*}
    multi sub ca(Int) { 'int' }
    BEGIN &ca.add_dispatchee(sub (Str $) { 'str' });
    BEGIN $called = ca('y');
    ca('z')
}
is $called, 'str', 'a later BEGIN calls the dispatchee an earlier one added';
is calls-added(), 'str', 'the run calls it too';
