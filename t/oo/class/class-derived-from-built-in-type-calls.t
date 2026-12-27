use Test;

# Methods of objects whose class derives from a built-in type.

plan 10;

subtest 'a text method of an is Str object answers its class' => {
    plan 12;
    my class A is Str { }
    my $s = A.new(:value("aB c"));
    is $s.uc.^name, 'A', '.uc';
    is $s.uc, 'AB C', 'and the text';
    is $s.flip.^name, 'A', '.flip';
    is $s.trim.^name, 'A', '.trim';
    is $s.substr(1).^name, 'A', '.substr';
    is $s.subst("a", "x").^name, 'A', '.subst';
    is $s.words[0].^name, 'A', '.words';
    is $s.comb[0].^name, 'A', '.comb';
    is $s.split(" ")[0].^name, 'A', '.split';
    is ($s ~ "x").^name, 'Str', 'infix ~ makes a plain Str';
    is ($s x 2).^name, 'Str', 'so does infix x';
    given $s { is uc($_).^name, 'A', 'the function form' }
}

subtest 'they read the text, not an own Str' => {
    plan 6;
    my class A is Str { method Str { "S!" } }
    my $s = A.new(:value("ab"));
    is $s.uc.raku, '"AB"', '.uc';
    is $s.flip.raku, '"ba"', '.flip';
    is A.new(:value("")).tc.^name, 'A', 'an empty text';
    is $s.chars, 2, '.chars';
    ok $s ~~ /a/, 'a regex too';
    is $s ~ "x", 'abx', 'infix ~ too';
}

subtest 'a number or a text as a list of itself' => {
    plan 8;
    my class A is Int { }
    my $n = A.new(5);
    is $n.list[0].^name, 'A', '.list';
    is $n.unique[0].^name, 'A', '.unique';
    is $n.pick.^name, 'A', '.pick';
    is $n.sum.^name, 'Int', '.sum';
    is $n.Set.keys[0].^name, 'A', '.Set';
    my class B is Str { }
    my $s = B.new(:value("ab"));
    is $s.list[0].^name, 'B', '.list of a text';
    is $s.head.^name, 'B', '.head';
    is $s.reverse[0].^name, 'B', '.reverse';
}

subtest 'classify-list fills an is Hash object' => {
    plan 3;
    my class A is Hash { }
    my $h = A.new;
    ok $h.classify-list({ $_ %% 2 ?? "e" !! "o" }, 1..4) === $h, 'and answers it';
    is-deeply $h<e>.List, (2, 4), 'one class';
    ok $h.categorize-list({ "x" }, 4) === $h, 'categorize-list';
}

subtest 'callsame in the new of an is Match class' => {
    plan 4;
    my class A is Match { has $.t = 3; method new(|c) { callsame } }
    my $m = A.new(:orig("abc"), :from(0), :pos(2));
    is $m.^name, 'A', 'the class';
    is $m.to, 2, '.to';
    is ~$m, 'ab', 'the text';
    is $m.t, 3, 'a default';
}

subtest 'callsame in the new of an is Failure class' => {
    plan 2;
    my class A is Failure { method new(|c) { callsame } }
    my $f = A.new("boom");
    is $f.exception.message, 'boom', 'the message';
    is $f.^name, 'A', 'the class';
    $f.so;
}

subtest 'a Proc that ran nothing' => {
    plan 5;
    my $p = Proc.new;
    is $p.exitcode, 1, '.exitcode';
    is +$p, 1, 'its number';
    is-deeply $p.command, [], '.command';
    my class A is Proc { }
    nok A.new.so, '.so of a derived class';
    nok ?A.new, 'and prefix ?';
}

subtest 'is Capture' => {
    plan 3;
    my class A is Capture { has $.t = 7 }
    is A.new(:list(1, 2), :hash({ :a(1) })).raku, 'A.new(list => (1, 2), hash => {:a(1)})', '.raku';
    is A.new(:list(1, 2)).gist, 'A.new(list => (1, 2))', '.gist';
    is A.new.gist, 'A.new', 'without parts';
}

{
    my class A is Supplier { }
    is A.new.raku, 'A.new(taplist => Supplier::TapList.new)', 'is Supplier: .raku';
}

{
    my class A is Seq { }
    is A.new(().iterator).not, True, 'an empty is Seq object: .not';
}
