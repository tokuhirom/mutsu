use Test;

# A phaser written over a block is a scope of its own; one written over a bare
# statement runs in the scope around it (ADR-23781).

plan 12;

my @seen;

{
    my $v = 'outer';
    {
        LEAVE { my $v = 'inner'; @seen.push($v) }
        @seen.push($v);
    }
    is-deeply @seen, ['outer', 'inner'], 'a my in LEAVE does not reach the block';
    is $v, 'outer', 'nor the scope around it';
}

{
    @seen = ();
    my @v = 1, 2;
    { LEAVE { my @v = 3, 4; @seen.append(@v) } }
    is-deeply @seen, [3, 4], 'an array declared in LEAVE';
    is-deeply @v, [1, 2], 'the outer array is untouched';
}

{
    @seen = ();
    my %h = a => 1;
    sub leave-hash { LEAVE { my %h = b => 2; @seen.push(%h.keys.join) }; 1 }
    leave-hash;
    is-deeply @seen, ['b'], 'a hash declared in the LEAVE of a routine';
    is %h.keys.join, 'a', 'the outer hash is untouched';
}

{
    @seen = ();
    constant K = 'outer';
    { LEAVE { constant K = 'inner'; @seen.push(K) }; @seen.push(K) }
    is-deeply @seen, ['outer', 'inner'], 'a constant declared in LEAVE';
}

{
    @seen = ();
    my $v = 'outer';
    {
        KEEP { my $v = 'keep'; @seen.push($v) }
        UNDO { my $v = 'undo'; @seen.push($v) }
        1
    }
    is-deeply @seen, ['keep'], 'KEEP and UNDO each have their own scope';
    is $v, 'outer', 'and leave the outer one alone';
}

{
    @seen = ();
    { LEAVE { my class C { method m { 'leave' } }; @seen.push(C.m) }; 1 }
    is-deeply @seen, ['leave'], 'a class declared in LEAVE';
}

{
    my $n = 0;
    { LEAVE $n++; 1 }
    is $n, 1, 'a phaser over a bare statement writes to the scope around it';
}

{
    my class Outer { method m { 'outer' } }
    my $got;
    {
        my class Outer { method m { 'inner' } }
        my &c = { Outer.m };
        $got = c() ~ ' ' ~ (-> { { Outer.m }() })();
    }
    is $got ~ ' ' ~ Outer.m, 'inner inner outer', 'a closure sees the class of its block';
}
