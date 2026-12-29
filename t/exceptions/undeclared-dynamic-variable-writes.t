use Test;

# Every write to a dynamic variable needs a declaration in the callers, not
# only the plain assignment.

plan 4;

subtest 'a variable that nobody declares' => {
    my @writes =
        { $*nope = 1 }, { $*nope++ }, { ++$*nope }, { $*nope-- }, { $*nope += 1 },
        { $*nope := 1 }, { ($*nope, my $) = 1, 2 }, { $*nope[0] = 1 }, { $*nope<a> = 1 },
        { @*nope[0] = 1 }, { @*nope[0]++ }, { %*nope<a> = 1 }, { %*nope<a><b> = 1 };
    for @writes.kv -> $i, &write {
        try write();
        ok $!, "write $i dies";
        nok defined($*nope), 'and leaves no variable behind';
    }
}

subtest 'one whose scope has ended' => {
    my &c;
    { my $*gone = 1; &c = { $*gone = 5 } }
    throws-like { c() }, X::Dynamic::NotFound, 'is not there any more';
    { my $*gone = 2; c(); is $*gone, 5, 'the caller\'s is written' }
}

subtest 'one that a caller declares' => {
    sub write { @*list[1] = 2; %*map<a>++; $*n++; ($*x, my $) = 3, 4; $*y := 5 }
    my @*list = 1,;
    my %*map;
    my $*n = 1;
    my $*x;
    my $*y;
    write();
    is-deeply @*list, [1, 2], 'an element of an array';
    is-deeply %*map, %(a => 1), 'a key of a hash';
    is ($*n, $*x, $*y).join(' '), '2 3 5', 'scalars';
    sub param($*p is copy) { step() }
    sub step { $*p++; $*p }
    is param(3), 4, 'a parameter';
}

our $counter = 1;
our @items = 1, 2;

subtest 'a package variable of GLOBAL' => {
    sub step { $*counter++; $*counter += 2; @*items[0] = 9; @*items.push: 3 }
    step();
    is $counter, 4, 'a scalar';
    is-deeply @items, [9, 2, 3], 'an array';
    { my $*counter = 7; step(); is $*counter, 10, 'a declaration comes first' }
    is $counter, 4, 'and hides it';
}
