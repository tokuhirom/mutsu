use Test;

plan 4;

class PathAccessor {
    method at($container, *@steps) is rw {
        my $root := $container;
        for @steps -> $step {
            $root := $root{$step};
        }
        return-rw $root;
    }
}

sub add-copy(\container, @path, $step, $value) {
    my $root = container.deepmap({ .clone });
    PathAccessor.at($root, |@path){$step} = $value;
    $root;
}

my %original = a => { b => 1 };
my %result = add-copy(%original, ["a"], "c", 2);

is-deeply %original, { a => { b => 1 } },
    "package rw accessor does not mutate the original hash";
is-deeply %result, { a => { b => 1, c => 2 } },
    "package rw accessor updates the copied hash";

my %array-original = a => [1];

# `{1}` on the array the path leads to is an associative store, which an array
# does not take.
throws-like { add-copy(%array-original, ["a"], 1, 2) }, Exception,
    message => /'does not support associative indexing'/,
    "package rw accessor refuses a key on an array";
is-deeply %array-original, { a => [1] },
    "package rw accessor does not mutate the original array";
