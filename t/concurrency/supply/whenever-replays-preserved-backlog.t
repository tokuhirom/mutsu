use v6;
use Test;

plan 5;

# A `whenever` on a `Supplier::Preserving` supply hands the values emitted
# before the tap to its body, then follows the supply (#23271).

{
    my $in = Supplier::Preserving.new;
    $in.emit($_) for 1, 2;
    my $s = supply {
        whenever $in.Supply {
            emit $_;
            $in.emit(10) if $_ == 1;
        }
    }
    my @got;
    $s.tap({ @got.push: $_ });
    $in.emit(4);
    is @got.join(','), '1,2,10,4', 'a value emitted during the replay comes after the older ones';
}

{
    my $in = Supplier::Preserving.new;
    $in.emit($_) for 1..3;
    my $s = supply {
        whenever $in.Supply {
            emit $_;
            done if $_ == 2;
        }
    }
    my @got;
    my $done = 0;
    $s.tap({ @got.push: $_ }, done => { $done++ });
    $in.emit(4);
    is @got.join(','), '1,2', 'done during the replay ends the block';
    is $done, 1, 'done is delivered once';
}

{
    my $in = Supplier::Preserving.new;
    $in.emit($_) for 1..3;
    my $s = supply {
        whenever $in.Supply {
            emit $_;
            LAST { emit 'last' }
        }
    }
    my @got;
    $s.tap({ @got.push: $_ }, done => { @got.push: 'done' });
    $in.emit(4);
    $in.done;
    is @got.join(','), '1,2,3,4,last,done', 'the live values follow the replayed ones';
}

# Values emitted by another thread while the supply is being tapped arrive
# once each and in order.
{
    my $bad = 0;
    for ^40 {
        my $in = Supplier::Preserving.new;
        my $s = supply { whenever $in.Supply { emit $_ } }
        my $sender = start { $in.emit($_) for ^30 }
        my $ch = $s.Channel;
        my @got = $ch.receive xx 30;
        await $sender;
        $bad++ unless @got.join(',') eq (^30).join(',');
    }
    is $bad, 0, 'values emitted by another thread during the tap arrive in order';
}
