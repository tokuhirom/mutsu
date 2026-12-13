use Test;

# An `emit` in a sub or method called from a `whenever` body of a `supply`
# block reaches that supply when a `react` consumes it and replays a static
# inner source (#21449, JSON::Stream).

plan 5;

sub e($x) { emit $x }

{
    my @got;
    react { whenever supply { whenever Supply.from-list([1, 2]) { e($_) } } -> $v { @got.push($v) } }
    is-deeply @got, [1, 2], 'a sub emits from a replayed whenever body';
}

{
    my @got;
    react {
        whenever supply { whenever Supply.from-list([1, 2]) -> $v { e($v * 10) } } -> $v {
            @got.push($v);
        }
    }
    is-deeply @got, [10, 20], 'with a pointy whenever body';
}

class Q { method go($x) { emit "k" => $x } }

{
    my $q = Q.new;
    my @got;
    react {
        whenever supply { whenever Supply.from-list(['ab']) -> $c { $q.go($_) for $c.comb } } -> (:$key, :$value) {
            @got.push("$key=$value");
        }
    }
    is-deeply @got, ['k=a', 'k=b'], 'a method emits pairs from a replayed whenever body';
}

{
    my @got;
    react {
        whenever supply {
            whenever Supply.from-list([1]) { e($_) }
            whenever Supply.from-list([2]) { emit $_ }
        } -> $v { @got.push($v) }
    }
    is-deeply @got.sort.List, (1, 2), 'a sub emit and a direct emit in sibling whenevers';
}

{
    my @got;
    my $s = supply { whenever Supply.from-list([3, 4]) { e($_) } };
    $s.tap: { @got.push($_) };
    is-deeply @got, [3, 4], 'the tap path is unchanged';
}
