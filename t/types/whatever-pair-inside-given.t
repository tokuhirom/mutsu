use v6;
use Test;

# The `*` of `5 => *` is the argument, also when a `given $w` of the caller is
# running.

plan 6;

my $c = (5 => *);
my $w = 7;
sub inner { my $code = (5 => *); $code(1) }

given $w {
    when 7 {
        is-deeply $c(1), 5 => 1, "called in a when";
        is-deeply $c.(2), 5 => 2, "as a method call";
        is-deeply (1, 2).map($c).List, (5 => 1, 5 => 2), "by map";
        is-deeply inner(), 5 => 1, "in a routine";
        my $p = (5 => $_);
        $w = 8;
        is $p.value, 8, "a Pair of the topic itself still holds the source's container";
    }
}
is $w, 8, "the source is as assigned";
