use Test;

# Built-ins that take the text of a list read the results of `.map` in it first.

plan 46;

{
    my @a = 1, 2, 3;
    is ("abc".subst("b", { [@a.map(* + 1), 1] })).gist, 'a2 3 4 1c', '"abc".subst("b", { [@a.map(* + 1), 1] })';
}

{
    my @a = 1, 2, 3;
    $_ = "abc";
    s/b/{ [@a.map(* + 1), 1] }/;
    is ($_).gist, 'a2 3 4 1c', '$_ = "abc"; s/b/{ [@a.map(* + 1), 1] }/';
}

{
    my @a = 1, 2, 3;
    is ("abc".subst(/b/, { [@a.map(* + 1), 1] }, :g)).gist, 'a2 3 4 1c', '"abc".subst(/b/, { [@a.map(* + 1), 1] }, :g)';
}

{
    my @a = 1, 2, 3;
    is ("abc".subst("b", { @a.map(* + 1) })).gist, 'a2 3 4c', '"abc".subst("b", { @a.map(* + 1) })';
}

{
    my @a = 1, 2, 3;
    $_ = "abc";
    s[b] = [@a.map(* + 1), 1];
    is ($_).gist, 'a2 3 4 1c', '$_ = "abc"; s[b] = [@a.map(* + 1), 1]';
}

{
    my @a = 1, 2, 3;
    is ("abc".trans("b" => { [@a.map(* + 1), 1] })).gist, 'a2 3 4 1c', '"abc".trans("b" => { [@a.map(* + 1), 1] })';
}

{
    my @a = 1, 2, 3;
    is ([@a.map(* + 1), 1] cmp "2").gist, 'More', '[@a.map(* + 1), 1] cmp "2"';
}

{
    my @a = 1, 2, 3;
    is ("2" cmp [@a.map(* + 1), 1]).gist, 'Less', '"2" cmp [@a.map(* + 1), 1]';
}

{
    my @a = 1, 2, 3;
    is ([@a.map(* + 1), 1] coll "2").gist, 'More', '[@a.map(* + 1), 1] coll "2"';
}

{
    my @a = 1, 2, 3;
    is ([@a.map(* + 1), 1] unicmp "2").gist, 'More', '[@a.map(* + 1), 1] unicmp "2"';
}

{
    my @a = 1, 2, 3;
    is ([@a.map(* + 1), 1] leg "2").gist, 'More', '[@a.map(* + 1), 1] leg "2"';
}

{
    my @a = 1, 2, 3;
    is ([@a.map(* + 1), 1] before "2").gist, 'False', '[@a.map(* + 1), 1] before "2"';
}

{
    my @a = 1, 2, 3;
    is ([@a.map(* + 1), 1] cmp [1,2]).gist, 'More', '[@a.map(* + 1), 1] cmp [1,2]';
}

{
    my @a = 1, 2, 3;
    is (("2", [@a.map(* + 1), 1]).sort).gist, '(2 [(2 3 4) 1])', '("2", [@a.map(* + 1), 1]).sort';
}

{
    my @a = 1, 2, 3;
    is (max("2", [@a.map(* + 1), 1])).gist, '[(2 3 4) 1]', 'max("2", [@a.map(* + 1), 1])';
}

{
    my @a = 1, 2, 3;
    my %h = [@a.map(* + 1), 1] => 1;
    is (%h).gist, '{2 3 4 1 => 1}', 'my %h = [@a.map(* + 1), 1] => 1';
}

{
    my @a = 1, 2, 3;
    my %h;
    %h{[@a.map(* + 1), 1]} = 1;
    is (%h).gist, '{1 => (Any), 2 3 4 => 1}', 'my %h; %h{[@a.map(* + 1), 1]} = 1';
}

{
    my @a = 1, 2, 3;
    my %h;
    %h{$([@a.map(* + 1), 1])} = 1;
    is (%h).gist, '{2 3 4 1 => 1}', 'my %h; %h{$([@a.map(* + 1), 1])} = 1';
}

{
    my @a = 1, 2, 3;
    my %h = ([@a.map(* + 1), 1], 1);
    is (%h).gist, '{2 3 4 1 => 1}', 'my %h = ([@a.map(* + 1), 1], 1)';
}

{
    my @a = 1, 2, 3;
    my %h;
    %h.push([@a.map(* + 1), 1] => 1);
    is (%h).gist, '{2 3 4 1 => 1}', 'my %h; %h.push([@a.map(* + 1), 1] => 1)';
}

{
    my @a = 1, 2, 3;
    is ({[@a.map(* + 1), 1] => 1}).gist, '{2 3 4 1 => 1}', '{[@a.map(* + 1), 1] => 1}';
}

{
    my @a = 1, 2, 3;
    is (([@a.map(* + 1), 1] => 1).Hash).gist, '{2 3 4 1 => 1}', '([@a.map(* + 1), 1] => 1).Hash';
}

{
    my @a = 1, 2, 3;
    is ((([@a.map(* + 1), 1]) X=> 1).hash).gist, '{1 => 1, 2 3 4 => 1}', '(([@a.map(* + 1), 1]) X=> 1).hash';
}

{
    my @a = 1, 2, 3;
    is (classify({ [@a.map(* + 1), 1] }, 1)).gist, '{(2 3 4) => {1 => [1]}}', 'classify({ [@a.map(* + 1), 1] }, 1)';
}

{
    my @a = 1, 2, 3;
    is ((1,).categorize({ [@a.map(* + 1), 1] })).gist, '{1 => [1], 2 => {3 => {4 => [1]}}}', '(1,).categorize({ [@a.map(* + 1), 1] })';
}

{
    my @a = 1, 2, 3;
    my Str() $s = [@a.map(* + 1), 1];
    is ($s).gist, '2 3 4 1', 'my Str() $s = [@a.map(* + 1), 1]';
}

{
    my @a = 1, 2, 3;
    sub f(Str() $s) { $s };
    is (f [@a.map(* + 1), 1]).gist, '2 3 4 1', 'f [@a.map(* + 1), 1]';
}

{
    my @a = 1, 2, 3;
    class C1 { has Str() $.s };
    is (C1.new(s => [@a.map(* + 1), 1]).s).gist, '2 3 4 1', 'C1.new(s => [@a.map(* + 1), 1]).s';
}

{
    my @a = 1, 2, 3;
    my Str() @s = [@a.map(* + 1), 1],;
    is (@s).gist, '[2 3 4 1]', 'my Str() @s = [@a.map(* + 1), 1],';
}

{
    my @a = 1, 2, 3;
    sub f(--> Str()) { [@a.map(* + 1), 1] };
    is (f).gist, '2 3 4 1', 'sub f(--> Str()) { [@a.map(* + 1), 1] }';
}

{
    my @a = 1, 2, 3;
    is (Str([@a.map(* + 1), 1])).gist, '2 3 4 1', 'Str([@a.map(* + 1), 1])';
}

{
    my @a = 1, 2, 3;
    try await Promise.broken([@a.map(* + 1), 1]);
    is ($!.message).gist, '2 3 4 1', '$!.message';
}

{
    my @a = 1, 2, 3;
    my $p = Promise.new;
    $p.break([@a.map(* + 1), 1]);
    is ($p.cause.message).gist, '2 3 4 1', '$p.cause.message';
}

{
    my @a = 1, 2, 3;
    is (([@a.map(* + 1), 1] | 1).raku).gist, 'any([(2, 3, 4).Seq, 1], 1)', '([@a.map(* + 1), 1] | 1).raku';
}

{
    my @a = 1, 2, 3;
    is (([@a.map(* + 1), 1] | 1).gist).gist, 'any([(2 3 4) 1], 1)', '([@a.map(* + 1), 1] | 1).gist';
}

{
    my @a = 1, 2, 3;
    is (any([@a.map(* + 1), 1], 1)).gist, 'any([(2 3 4) 1], 1)', 'any([@a.map(* + 1), 1], 1)';
}

{
    my @a = 1, 2, 3;
    try { my Int $i = [@a.map(* + 1), 1] };
    is ($!.message).gist, 'Type check failed in assignment to $i; expected Int but got Array ([(2, 3, 4).Seq, 1])', '$!.message';
}

{
    my @a = 1, 2, 3;
    sub f(Int $i) {};
    try { f([@a.map(* + 1), 1]) };
    is ($!.message).gist, 'Type check failed in binding to parameter \'$i\'; expected Int but got Array ([(2, 3, 4).Seq, 1])', '$!.message';
}

{
    my @a = 1, 2, 3;
    try { my Int @i = [@a.map(* + 1), 1],;
    };
    is ($!.message).gist, 'Type check failed for an element of @i; expected Int but got Array ([(2, 3, 4).Seq, 1])', '$!.message';
}

{
    my @a = 1, 2, 3;
    sub f(--> Int) { [@a.map(* + 1), 1] };
    try { f };
    is ($!.message).gist, 'Type check failed for return value; expected Int but got Array ([(2, 3, 4).Seq, 1])', '$!.message';
}

{
    my @a = 1, 2, 3;
    class C2 { has Int $.s };
    try { C2.new(s => [@a.map(* + 1), 1]).s };
    is ($!.message).gist, 'Type check failed in assignment to $!s; expected Int but got Array ([(2, 3, 4).Seq, 1])', '$!.message';
}

{
    my @a = 1, 2, 3;
    try await Promise.broken([@a.map(* + 1), 1]);
    is $!.message, '2 3 4 1', 'the reason of a broken promise';
    my $p = Promise.new;
    $p.break([@a.map(* + 1), 1]);
    is $p.cause.message, '2 3 4 1', '$p.break';
}

{
    my @a = 1, 2, 3;
    my %*ENV = %*ENV, ZZ => [@a.map(* + 1), 1];
    my $proc = run $*EXECUTABLE, '-e', 'print %*ENV<ZZ>', :out, :env(%*ENV);
    is $proc.out.slurp(:close), '2 3 4 1', 'a variable of the environment of a process';
}

{
    my @a = 1, 2, 3;
    lives-ok { set(1, [@a.map({ die "x" }), 1]) }, 'an element that cannot be read is still a key';
    is ("1 2" ~~ [@a.map({ die "x" }), 1]), False, 'a string does not read the list it is matched with';
}
