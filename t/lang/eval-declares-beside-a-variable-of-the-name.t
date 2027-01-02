use Test;

# What an `EVAL` declares is its own: a variable of the same name around it
# keeps its value, and the code of the `EVAL` means the nearer one.

plan 23;

{
    my $s = 38;
    sub regex-code { EVAL(Q｢my $s = 1; "x" ~~ /x { $s = 2 }/; $s｣) }
    is regex-code(), 2, 'the code of a regex writes the variable of the EVAL';
    is $s, 38, '... and not the one around the sub';
}

{
    my @s = 38;
    sub our-array { EVAL(Q｢our @s = 74, 75; @s.elems｣) }
    is our-array(), 2, 'an `our @s` of an EVAL is read there';
    is @s.join, '38', '... and the variable around the sub keeps its value';
}

{
    my %s = a => 1;
    sub our-hash { EVAL(Q｢our %s = b => 2; %s.keys.join｣) }
    is our-hash(), 'b', 'the same for a hash';
    is %s.keys.join, 'a', '... and the one around it';
}

{
    my &s = { 38 };
    sub state-code { EVAL(Q｢state &s = { 74 }; s()｣) }
    is state-code(), 74, 'a `state &s` of an EVAL is called there';
    is s(), 38, '... and the one around the sub stays';
}

{
    my $s = 38;
    sub state-in-map { (1,).map({ EVAL(Q｢state $s = 74; 1｣); $s }).join }
    is state-in-map(), '38', 'a `state` of an EVAL in a `.map` block ends with the EVAL';
    sub state-in-grep { my $seen; (1,).grep({ EVAL(Q｢state $s = 74; 1｣); $seen = $s }).eager; $seen }
    is state-in-grep(), 38, '... and in a `.grep` block';
    sub write-after-state { (1,).map({ EVAL(Q｢state $s = 74; 1｣); $s = 3 }).eager }
    write-after-state();
    is $s, 3, 'a write after the EVAL reaches the variable around the sub';
}

{
    my %s = a => 1;
    sub state-hash { (1,).map({ EVAL(Q｢state %s = b => 1; 1｣); %s.keys.join }).join }
    is state-hash(), 'a', 'a `state %s` of an EVAL in a `.map` block';
}

{
    my $q = 74;
    my @q = 7, 4;
    sub in-closure { my &c = { EVAL(Q｢$q｣) }; c() }
    sub array-in-closure { my &c = { EVAL(Q｢@q｣).join }; c() }
    is (1,).map({ my $q = 91; in-closure() }).join, '74',
        'an EVAL in a closure of a sub called from a `.map` block with a variable of the name';
    is (1,).map({ my @q = 9, 1; array-in-closure() }).join, '74', '... an array';
    my $seen;
    (1,).grep({ my $q = 91; $seen = in-closure() }).eager;
    is $seen, 74, '... from a `.grep` block';
    sub in-start { await start { EVAL(Q｢$q｣) } }
    is (1,).map({ my $q = 91; in-start() }).join, '74', '... in a `start` block';
    is in-closure(), 74, '... called directly';
}

{
    my &s = { 1 };
    sub regex-writes-code { EVAL(Q｢my &s = { 5 }; "x" ~~ /x { &s = { 9 } }/; s()｣) }
    sub outer-code { s() }
    is regex-writes-code(), 9, 'the code of a regex writes the code variable of the EVAL';
    is outer-code(), 1, '... and not the one around the sub';
}

my Int $n = 38;
module M {
    my Int $n = 18;
    sub f() { (1, 2).map({ EVAL(Q｢$n += 3; $n｣) }).join(',') }
    our sub h { $n }
    {
        my $n = 28;
        my $cc = { f() };
        is $cc(), '21,24', 'an EVAL in a `.map` block of a sub called from a closure beside a namesake';
        is $n, 28, '... leaves the variable beside the closure alone';
    }
}
is M::h(), 24, '... and writes the one of the module';
is $n, 38, '... and not the one of the file';
