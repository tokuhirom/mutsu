use Test;

# Inline callbacks borrow the consuming frame for their temporary bindings.
# A caller's topic must not become a binding owned by that frame after map,
# grep, or first returns; a callback's lexical topic still comes from the
# scope where it was created.
plan 9;

sub consume-map() {
    my $mapped = (1, 2).map(-> $item { $item ~ ':' ~ ($_ // 'nil') }).join(',');
    $mapped ~ ';' ~ ($_ // 'nil')
}

sub consume-grep() {
    my $kept = (1, 2).grep(-> $item { !$_.defined && $item > 0 }).join(',');
    $kept ~ ';' ~ ($_ // 'nil')
}

sub consume-first() {
    my $found = (1, 2).first(-> $item { !$_.defined && $item > 0 });
    $found ~ ';' ~ ($_ // 'nil')
}

for 'caller' {
    is consume-map(), '1:nil,2:nil;nil', 'map leaves a topic-free routine topic-free';
    is consume-grep(), '1,2;nil', 'grep leaves a topic-free routine topic-free';
    is consume-first(), '1;nil', 'first leaves a topic-free routine topic-free';
    is $_, 'caller', 'the calling frame keeps its own topic';
}

for 'creator' {
    my &callback = -> $item { $item ~ ':' ~ $_ };
    for 'consumer' {
        is (1, 2).map(&callback).join(','), '1:creator,2:creator',
            'map reads the callback creation scope';
        is (1, 2).grep(-> $item { $_ eq 'consumer' }).join(','), '1,2',
            'grep reads the local consuming scope';
        is (1, 2).first(-> $item { $_ eq 'consumer' }), 1,
            'first reads the local consuming scope';
        is $_, 'consumer', 'nested inline loops restore the local topic';
    }
}

my $*tone = 'creator';
my &dynamic-callback = -> $item { $item ~ ':' ~ $*tone };
{
    my $*tone = 'consumer';
    is (1, 2).map(&dynamic-callback).join(','), '1:consumer,2:consumer',
        'a dynamic capture still gives the consuming scope priority';
}
