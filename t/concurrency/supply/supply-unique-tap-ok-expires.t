use lib 'roast/packages/Test-Helpers/lib';
use Test;
use Test::Tap;

# NOTE: the Supplier is `$src`, not `$s`, on purpose. `Test::Tap::tap-ok`'s own
# first parameter is `$s`, and a caller closure whose captured lexical collides
# with a callee parameter is shadowed when the closure is invoked from a nested
# block that reads that parameter -- see
# todo/deep/closure-capture-shadowed-by-colliding-callee-parameter.md.

# Timing: each gap is 0.5s against an expiry of 0.8s, so a key seen two gaps
# ago (1.0s) has expired and one seen one gap ago (0.5s) has not. `sleep` never
# undershoots, so the first margin is exact; the second leaves 0.3s for a sleep
# that overshoots under CPU contention. (Was 1.5s against 2s: 9s per file.)

plan 2;

{
    my $src = Supplier.new;
    tap-ok $src.Supply.unique(:expires(0.8)),
      [1, 2, 3, 1, 2],
      "tap-ok honors Supply.unique(:expires) for supplier-backed supplies",
      :after-tap({
          $src.emit(1);
          sleep 0.5;
          $src.emit(2);
          sleep 0.5;
          $src.emit(3);
          sleep 0.5;
          $src.emit(1);
          $src.emit(2);
          $src.emit(3); # still within expiry window of the previous 3
          $src.done;
      });
}

{
    my $src = Supplier.new;
    tap-ok $src.Supply.unique(
        :as(*.substr(0, 1)),
        :with({ $^a.lc eq $^b.lc }),
        :expires(0.8),
    ),
      [<a bb c B>],
      "tap-ok applies :as/:with/:expires together on supplier-backed unique",
      :after-tap({
          $src.emit("a");
          sleep 0.5;
          $src.emit("bb");
          sleep 0.5;
          $src.emit("B");  # same key as "bb"
          sleep 0.5;
          $src.emit("c");
          $src.emit("B");
          $src.emit("bb"); # same key as "B"
          $src.done;
      });
}
