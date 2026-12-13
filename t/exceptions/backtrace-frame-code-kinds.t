use v6;
use Test;

# `Backtrace.new`'s own head frame is a method of `Backtrace`, and the frame
# of an anonymous block answers a `Block`, not a `Routine`, so a walk for the
# calling routine's package finds the right one (#21860).

plan 5;

my $head = Backtrace.new.list[0];
is $head.code.^name, 'Method', 'the head frame is a method';
is $head.code.package.^name, 'Backtrace', 'of Backtrace';

sub caller-package() {
    for Backtrace.new -> $b {
        next unless $b.code ~~ Routine;
        my $p = $b.code.package.^name;
        next if $p eq 'Backtrace' || $b.code.name eq 'caller-package';
        return $p;
    }
}

class Foo {
    method direct() { caller-package() }
    method make() { return { caller-package() } }
}
class Bar {
    method via(&c) { c() }
}

is Foo.direct, 'Foo', 'a method frame names its class';
is Bar.via(Foo.make), 'Bar', 'a block frame is skipped: the routine that called it counts';
my &blk = { Backtrace.new.list.first({ .subname eq "" }) };
my $bf = blk();
ok $bf.code ~~ Block && $bf.code !~~ Routine, "an anonymous block's frame answers a Block";
