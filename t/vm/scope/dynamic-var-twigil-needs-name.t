use Test;

# `$*` is a dynamic variable only with a name after it; otherwise it is the
# anonymous `$` followed by an infix `*` (#20464).

plan 4;

{
    CONTROL { default { .resume } }    # the anonymous `$` is undefined
    my $r = 0;
    given 4 { $r = ($*.Int) }
    is $r, 0, '$*.Int is the anonymous $ times the topic\'s .Int';
}

ok $*PID > 0, 'a dynamic variable with a name still parses';
isa-ok $*CWD, IO::Path, '$*CWD';

my @a;
push(@a, $*KERNEL.name);
is @a.elems, 1, 'a dynamic variable as a push argument';
