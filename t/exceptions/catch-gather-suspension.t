use Test;

# A lazy gather that stops at a `take` raises nothing a CATCH may see.
plan 4;

class N { has @.c }
sub nodes($x) { gather { take $x; for $x.c { .take for nodes($_) } } }
my $tree = N.new(:c[N.new(:c[N.new]), N.new]);

my @seen;
sub count {
    CATCH { default { @seen.push: .message; .rethrow } }
    my @l = nodes($tree);
    @l.elems
}
is count, 4, 'nested gathers in an array';
is-deeply @seen, [], 'the CATCH beside it saw nothing';

sub walk {
    CATCH { default { @seen.push: .message; .resume } }
    my $n = 0;
    $n++ for nodes($tree);
    $n
}
is walk, 4, 'nested gathers in a loop';
is-deeply @seen, [], 'nothing again';
