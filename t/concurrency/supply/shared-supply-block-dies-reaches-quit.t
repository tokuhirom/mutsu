use v6;
use Test;

# The taps of a `share`d supply block hear the exception a `whenever` of the
# block dies with (#24548).
plan 9;

{
    my $source = Supplier.new;
    my $shared = supply {
        whenever $source.Supply { die "x" if $_ eq "b"; emit $_ }
    }.share;
    my (@got, @quit);
    $shared.tap({ @got.push: $_ }, quit => { @quit.push: "tap " ~ .message });
    $shared.grep({ True }).tap({ @got.push: "grep $_" }, quit => { @quit.push: "grep " ~ .message });
    $source.emit("a");
    lives-ok { $source.emit("b") }, 'the exception does not leave the emit when every tap hears it';
    is-deeply @got, ["a", "grep a"], 'both taps get the values before it';
    is-deeply @quit, ["tap x", "grep x"], 'both taps hear the exception';
    $source.emit("c");
    is +@got, 2, 'the block listens no more';
}

{
    my class Refused is Exception { method message { "refused" } }
    my $source = Supplier.new;
    my $shared = supply { whenever $source.Supply { Refused.new.throw } }.share;
    my $heard;
    my &quit = { when Refused { $heard = .message } };
    $shared.tap(-> $ { }, :&quit);
    $source.emit(1);
    is $heard, "refused", 'a typed exception reaches a handler with when';
}

{
    my $source = Supplier.new;
    my $shared = supply { whenever $source.Supply { die "x" } }.share;
    $shared.tap(-> $ { });
    throws-like { $source.emit(1) }, X::AdHoc, message => "x",
        'a tap without a quit handler throws it';
}

{
    my $source = Supplier.new;
    my $channel = supply { whenever $source.Supply { die "x" } }.share.Channel;
    $source.emit(1);
    throws-like { $channel.receive }, X::AdHoc, message => "x", 'a Channel of it fails';
}

{
    my $source = Supplier.new;
    my $shared = supply { whenever $source.Supply { die "x" } }.share;
    lives-ok { $source.emit(1) }, 'with no tap nobody hears it';
}

{
    my $source = Supplier.new;
    my $shared = supply { whenever $source.Supply { die "x" } }.share;
    my $heard;
    start { sleep .1; $source.emit(1) }
    react { whenever $shared { QUIT { default { $heard = .message } } } }
    is $heard, "x", 'a react hears it in QUIT';
}
