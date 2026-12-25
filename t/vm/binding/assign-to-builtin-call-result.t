use Test;

# An assignment to a call of a built-in routine assigns to what the routine
# answers: a container, or an immutable value that refuses it (#23819).

plan 13;

{
    my @a = 1, 2;
    throws-like { uc("a") = "x" }, Exception, 'uc() = ...',
        message => 'Cannot modify an immutable Str (A)';
    throws-like { elems(@a) = 4 }, Exception, 'elems() = ...',
        message => 'Cannot modify an immutable Int (2)';
    throws-like { substr("abc", 0, 1) = "Z" }, Exception, 'substr() = ...',
        message => 'Cannot modify an immutable Str (a)';
    throws-like { join(",", @a) = 4 }, Exception, 'join() = ...',
        message => 'Cannot modify an immutable Str (1,2)';
    push(@a, 3) = 7, 8;
    is-deeply @a, [7, 8], 'push() = ... assigns to the array';
    append(@a, 3) = 5;
    is-deeply @a, [5,], 'append() = ...';
}

{
    my @a = 1, 2;
    values(@a)[0] = 3;
    is-deeply @a, [3, 2], 'values(@a)[0] = ...';
    values(@a)[1]++;
    is-deeply @a, [3, 3], 'values(@a)[1]++';
    list(@a)[0] = 5;
    is-deeply @a, [5, 3], 'list(@a)[0] = ...';
    my %h = a => 1;
    values(%h)[0] = 3;
    is-deeply %h, { a => 3 }, 'values(%h)[0] = ...';
    kv(%h)[1] = 4;
    is-deeply %h, { a => 4 }, 'kv(%h)[1] = ...';
    pairs(%h)[0].value = 5;
    is-deeply %h, { a => 5 }, 'pairs(%h)[0].value = ...';
    is-deeply values(@a).List, (5, 3), 'values(@a) read';
}
