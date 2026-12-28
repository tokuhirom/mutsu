use Test;

# A `whenever` on the output of a Proc::Async sees all of it, also when a stage
# over the same stream is tapped beside it. Many run at once: what was lost was
# the first chunk, when the machine was busy.

plan 2;

my @seen = await (^40).map: {
    start {
        my $p = Proc::Async.new("sh", "-c", "echo a; sleep 0.02; echo b");
        my (@chunks, @last);
        react {
            whenever $p.stdout               { @chunks.push($_) }
            whenever $p.stdout.lines.tail(1) { @last.push($_) }
            whenever $p.start                { }
        }
        (@chunks.join, @last.join)
    }
};

is-deeply @seen.map(*[0]).unique.List, ("a\nb\n",), 'the whenever on the stream has every chunk';
is-deeply @seen.map(*[1]).unique.List, ('b',), 'the stage has the last line';
