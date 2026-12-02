use Test;

# A cycle routed through a non-`Gc` wrapper (a `Seq` body, a `Slip`, a
# `Junction`'s values) that was shared at one collect is reclaimed by a later
# collect once the other holder lets go (#19779). Before, the collect that
# found the cycle live through the shared wrapper dropped it from the
# candidate buffer, and the other holder's drop was a plain `Arc` decrement
# that never offered it again.

plan 4;

my $destroyed = 0;
class Holder { has $.g is rw; submethod DESTROY { $destroyed++ } }

{
    my %keep;
    for ^20 -> $i {
        my $h = Holder.new;
        $h.g = gather { take $h; take 1 };
        %keep{$i} = $h.g;
    }
    $*VM.request-garbage-collection;
    is $destroyed, 0, 'the cycles stay while another holder shares the Seq';
    %keep = ();
}
$*VM.request-garbage-collection;
is $destroyed, 20, 'a Seq cycle is reclaimed once the other holder lets go';

{
    $destroyed = 0;
    my @keep;
    for ^20 {
        my $h = Holder.new;
        $h.g = slip($h, 1);
        @keep[$_] := $h.g;
    }
    $*VM.request-garbage-collection;
    @keep = ();
}
$*VM.request-garbage-collection;
is $destroyed, 20, 'a Slip cycle is reclaimed the same way';

{
    $destroyed = 0;
    my @keep;
    for ^20 {
        my $h = Holder.new;
        $h.g = any($h, 1);
        @keep.push: $h.g;
    }
    $*VM.request-garbage-collection;
    @keep = ();
}
$*VM.request-garbage-collection;
is $destroyed, 20, 'a Junction cycle is reclaimed the same way';
