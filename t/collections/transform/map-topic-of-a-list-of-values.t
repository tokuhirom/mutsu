use Test;

# The topic of a .map over a list that holds values is immutable; over containers it writes them.

plan 143;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my %h = a => 1; try %h.kv.map({ $_ = 9 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.kv.map({ $_ = 9 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a => 1; try %h.kv.map({ $_ = 9; 1 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.kv.map({ $_ = 9; 1 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a => 1; try %h.kv.map({ $_++; 1 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.kv.map({ $_++; 1 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a => 1; try %h.kv.map({ s/./x/; 1 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.kv.map({ s/./x/; 1 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my $x = 1; try (5, $x).map({ $_ = 9 }).eager; out $!.defined, $x;
    is @out.join('~'), 'True1', 'my $x = 1; try (5, $x).map({ $_ = 9 }).eager; say $!.defined, $x';
}

{
    @out = ();
    my $x = 1; try (5, $x).map({ .=succ }).eager; out $!.defined, $x;
    is @out.join('~'), 'True1', 'my $x = 1; try (5, $x).map({ .=succ }).eager; say $!.defined, $x';
}

{
    @out = ();
    my $x = 1; try (5, $x).map({ $_++ }).eager; out $!.defined, $x;
    is @out.join('~'), 'True1', 'my $x = 1; try (5, $x).map({ $_++ }).eager; say $!.defined, $x';
}

{
    @out = ();
    my %h = a => 1; try %h.kv.grep({ $_ = 9 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.kv.grep({ $_ = 9 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a => 1; try %h.kv.first({ $_ = 9 }); out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.kv.first({ $_ = 9 }); say $!.defined, %h';
}

{
    @out = ();
    my @a = 1,2; try (@a Z @a).map({ $_ = 9 }).eager; out $!.^name;
    is @out.join('~'), 'X::AdHoc', 'my @a = 1,2; try (@a Z @a).map({ $_ = 9 }).eager; say $!.^name';
}

{
    @out = ();
    my @a = 1,2; try (@a Z @a).map({ .=succ }).eager; out $!.^name;
    is @out.join('~'), 'X::Method::NotFound', 'my @a = 1,2; try (@a Z @a).map({ .=succ }).eager; say $!.^name';
}

{
    @out = ();
    my @a = 1,2; try (@a Z @a).map({ $_[0] = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try (@a Z @a).map({ $_[0] = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try (@a X @a).grep({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try (@a X @a).grep({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.rotor(1).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.rotor(1).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.batch(1).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.batch(1).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.reverse.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a.reverse.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.keys.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.keys.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.pairs.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.pairs.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.combinations(1).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.combinations(1).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.permutations.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.permutations.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.map({$_ + 1}).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.map({$_ + 1}).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try "a b".words.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try "a b".words.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try "ab".comb.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try "ab".comb.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try (1..2).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try (1..2).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try (1 xx 2).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try (1 xx 2).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try (1,2,4...8).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try (1,2,4...8).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try set(1).keys.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try set(1).keys.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try (gather { take 1 }).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try (gather { take 1 }).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.sort.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a.sort.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.Seq.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a.Seq.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.antipairs.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.antipairs.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.kv.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.kv.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.pairup.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.pairup.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.produce(&[+]).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.produce(&[+]).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.unique.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a.unique.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.rotate.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a.rotate.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.head(1).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 2]', 'my @a = 1,2; try @a.head(1).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.tail(1).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[1 9]', 'my @a = 1,2; try @a.tail(1).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.flat.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a.flat.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.skip(1).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[1 9]', 'my @a = 1,2; try @a.skip(1).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.grep(1).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 2]', 'my @a = 1,2; try @a.grep(1).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.List.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.List.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.Slip.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a.Slip.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try (@a,).flat.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try (@a,).flat.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try (|@a,).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try (|@a,).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.values.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a.values.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a[0,1].map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'Nil[9 9]', 'my @a = 1,2; try @a[0,1].map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.minpairs.map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.minpairs.map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.classify({1}).map({ $_ = 9 }).eager; out $!.^name, @a;
    is @out.join('~'), 'X::AdHoc[1 2]', 'my @a = 1,2; try @a.classify({1}).map({ $_ = 9 }).eager; say $!.^name, @a';
}

{
    @out = ();
    my @a = 1,2; @a.map({ $_ }).map({ $_ = 9 }).eager; out @a;
    is @out.join('~'), '[9 9]', 'my @a = 1,2; @a.map({ $_ }).map({ $_ = 9 }).eager; say @a';
}

{
    @out = ();
    my @a = 1,2; @a.map({ $_ }).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[2 3]', 'my @a = 1,2; @a.map({ $_ }).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a = 1,2; my $x = 3; @a.map({ $x }).map({ $_++ }).eager; out $x;
    is @out.join('~'), '5', 'my @a = 1,2; my $x = 3; @a.map({ $x }).map({ $_++ }).eager; say $x';
}

{
    @out = ();
    my @a = 1,2; my $x = 3; @a.map({ my $y = $_ }).map({ $_++ }).eager.say;
    is @out.join('~'), '(1 2)
', 'my @a = 1,2; my $x = 3; @a.map({ my $y = $_ }).map({ $_++ }).eager.say';
}

{
    @out = ();
    my @a = 1,2; @a.map({ @a[0] }).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[3 2]', 'my @a = 1,2; @a.map({ @a[0] }).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a = [1],[2]; @a.map({ .[0] }).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[[2] [3]]', 'my @a = [1],[2]; @a.map({ .[0] }).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a = {a=>1},{a=>2}; @a.map({ .<a> }).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[{a => 2} {a => 3}]', 'my @a = {a=>1},{a=>2}; @a.map({ .<a> }).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a = {a=>1},{a=>2}; @a.map(*.<a>).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[{a => 2} {a => 3}]', 'my @a = {a=>1},{a=>2}; @a.map(*.<a>).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a = [1],[2]; @a.map(*[0]).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[[2] [3]]', 'my @a = [1],[2]; @a.map(*[0]).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my class C { has $.a is rw }; my @a = C.new(a=>1),; @a.map({ .a }).map({ $_++ }).eager; out @a[0].a;
    is @out.join('~'), '2', 'my class C { has $.a is rw }; my @a = C.new(a=>1),; @a.map({ .a }).map({ $_++ }).eager; say @a[0].a';
}

{
    @out = ();
    my class C { has $.a is rw }; my @a = C.new(a=>1),; @a.map(*.a).map({ $_++ }).eager; out @a[0].a;
    is @out.join('~'), '2', 'my class C { has $.a is rw }; my @a = C.new(a=>1),; @a.map(*.a).map({ $_++ }).eager; say @a[0].a';
}

{
    @out = ();
    my @a = a=>1,; my $x = 1; @a = (a => $x),; @a.map(*.value).map({ $_++ }).eager; out @a, $x;
    is @out.join('~'), '[a => 2]2', 'my @a = a=>1,; my $x = 1; @a = (a => $x),; @a.map(*.value).map({ $_++ }).eager; say @a, $x';
}

{
    @out = ();
    my @a = 1,2; @a.grep(1).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[2 2]', 'my @a = 1,2; @a.grep(1).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a = 1,2; my $i = 0; try @a.kv.map({ $_++ if $i++ %% 2; 1 }).eager; out $!.defined; out @a;
    is @out.join('~'), 'True~[1 2]', 'my @a = 1,2; my $i = 0; try @a.kv.map({ $_++ if $i++ %% 2; 1 }).eager; say $!.defined; say @a';
}

{
    @out = ();
    my @a = 1,2; my $i = 0; try @a.kv.map({ $_++ if $i++ !%% 2; 1 }).eager; out $!.defined; out @a;
    is @out.join('~'), 'False~[2 3]', 'my @a = 1,2; my $i = 0; try @a.kv.map({ $_++ if $i++ !%% 2; 1 }).eager; say $!.defined; say @a';
}

{
    @out = ();
    my %h = a=>1; my $i = 0; try %h.kv.map({ $_++ if $i++ !%% 2; 1 }).eager; out $!.defined; out %h;
    is @out.join('~'), 'False~{a => 2}', 'my %h = a=>1; my $i = 0; try %h.kv.map({ $_++ if $i++ !%% 2; 1 }).eager; say $!.defined; say %h';
}

{
    @out = ();
    my %h = a=>1; my $i = 0; try %h.kv.grep({ $_++ if $i++ !%% 2; 1 }).eager; out $!.defined; out %h;
    is @out.join('~'), 'False~{a => 2}', 'my %h = a=>1; my $i = 0; try %h.kv.grep({ $_++ if $i++ !%% 2; 1 }).eager; say $!.defined; say %h';
}

{
    @out = ();
    my %h = a=>1; my $i = 0; try %h.kv.first({ $_++ if $i++ !%% 2; 0 }); out $!.defined; out %h;
    is @out.join('~'), 'False~{a => 2}', 'my %h = a=>1; my $i = 0; try %h.kv.first({ $_++ if $i++ !%% 2; 0 }); say $!.defined; say %h';
}

{
    @out = ();
    my @a = 1,2; (gather { take-rw @a[0] }).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[2 2]', 'my @a = 1,2; (gather { take-rw @a[0] }).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a = 1,2; (gather { take-rw $_ for @a }).map({ $_++ }).eager; out @a;
    is @out.join('~'), '[2 3]', 'my @a = 1,2; (gather { take-rw $_ for @a }).map({ $_++ }).eager; say @a';
}

{
    @out = ();
    my @a = 1,2; (@a.pairs.map({ .value }).map({ $_++ })).eager; out @a;
    is @out.join('~'), '[2 3]', 'my @a = 1,2; (@a.pairs.map({ .value }).map({ $_++ })).eager; say @a';
}

{
    @out = ();
    my @a = [1,2],[2]; @a.flatmap({ .list }).map({ $_ = 3 }).eager; out @a;
    is @out.join('~'), '[[3 3] [3]]', 'my @a = [1,2],[2]; @a.flatmap({ .list }).map({ $_ = 3 }).eager; say @a';
}

{
    @out = ();
    my @a = 1,2; map({ $_ }, @a).map({ $_ = 9 }).eager; out @a;
    is @out.join('~'), '[9 9]', 'my @a = 1,2; map({ $_ }, @a).map({ $_ = 9 }).eager; say @a';
}

{
    @out = ();
    my @a = 1,2; try map({ $_ + 1 }, @a).map({ $_ = 9 }).eager; out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try map({ $_ + 1 }, @a).map({ $_ = 9 }).eager; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.map({ $_ + 1 }).grep({ $_ = 9 }).eager; out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try @a.map({ $_ + 1 }).grep({ $_ = 9 }).eager; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.map({ $_ + 1 }).first({ $_ = 9 }); out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try @a.map({ $_ + 1 }).first({ $_ = 9 }); say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.map({ $_ + 1 }).map({ .=succ }).eager.say; out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try @a.map({ $_ + 1 }).map({ .=succ }).eager.say; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.map({ [$_] }).map({ $_ = 9 }).eager.say; out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try @a.map({ [$_] }).map({ $_ = 9 }).eager.say; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.map({ $_ }).map({ s/1/2/; $_ }).eager.say; out $!.defined, @a;
    is @out.join('~'), '(2 2)
False[2 2]', 'my @a = 1,2; try @a.map({ $_ }).map({ s/1/2/; $_ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.map(~*).map({ s/1/2/; $_ }).eager.say; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try @a.map(~*).map({ s/1/2/; $_ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.sort(-*).map({ $_++ }).eager.say; out $!.defined, @a;
    is @out.join('~'), '(2 1)
False[1 2]', 'my @a = 1,2; try @a.sort(-*).map({ $_++ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (@a Z+ @a).map({ $_++ }).eager.say; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (@a Z+ @a).map({ $_++ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try zip(@a, @a).map({ $_++ }).eager.say; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try zip(@a, @a).map({ $_++ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try cross(@a, @a).map({ $_++ }).eager.say; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try cross(@a, @a).map({ $_++ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (@a Z @a).flat.map({ $_++ }).eager.say; out $!.defined, @a;
    is @out.join('~'), '(1 2 2 3)
False[3 4]', 'my @a = 1,2; try (@a Z @a).flat.map({ $_++ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (@a »+» 1).map({ $_++ }).eager.say; out $!.defined, @a;
    is @out.join('~'), '(2 3)
False[1 2]', 'my @a = 1,2; try (@a »+» 1).map({ $_++ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (1,2)>>.succ.map({ $_++ }).eager.say; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (1,2)>>.succ.map({ $_++ }).eager.say; say $!.defined, @a';
}

{
    @out = ();
    my $s = (1,2); try ($s »+» 1).map({ $_++ }).eager.say; out $!.defined;
    is @out.join('~'), 'True', 'my $s = (1,2); try ($s »+» 1).map({ $_++ }).eager.say; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.repeated.map({ $_++ }).eager; out $!.defined;
    is @out.join('~'), 'False', 'my @a = 1,2; try @a.repeated.map({ $_++ }).eager; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.squish.map({ $_++ }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[2 2]', 'my @a = 1,2; try @a.squish.map({ $_++ }).eager; say $!.defined, @a';
}

{
    @out = ();
    my %h = a=>1; try %h.sort.map({ $_ = 3 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.sort.map({ $_ = 3 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.invert.map({ $_ = 3 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.invert.map({ $_ = 3 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.antipairs.map({ $_ = 3 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.antipairs.map({ $_ = 3 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.map({ $_ = 3 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.map({ $_ = 3 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.pairs.map({ $_ = 3 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.pairs.map({ $_ = 3 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.list.map({ $_ = 3 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.list.map({ $_ = 3 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my @a = 1,2; try @a.maxpairs.map({ $_ = 3 }).eager; out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try @a.maxpairs.map({ $_ = 3 }).eager; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.snip(* < 2).map({ $_ = 3 }).eager; out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try @a.snip(* < 2).map({ $_ = 3 }).eager; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.snitch.map({ $_ = 3 }).eager; out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try @a.snitch.map({ $_ = 3 }).eager; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.categorize({1}).map({ $_ = 3 }).eager; out $!.defined;
    is @out.join('~'), 'True', 'my @a = 1,2; try @a.categorize({1}).map({ $_ = 3 }).eager; say $!.defined';
}

{
    @out = ();
    my @a = 1,2; try @a.lazy.map({ $_ = 3 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[3 3]', 'my @a = 1,2; try @a.lazy.map({ $_ = 3 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.toggle(* < 9).map({ $_ = 3 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[3 3]', 'my @a = 1,2; try @a.toggle(* < 9).map({ $_ = 3 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my class C { has $.a is rw }; my @a = C.new(a=>1),; @a>>.a.map({ $_++ }).eager; out @a[0].a;
    is @out.join('~'), '1', 'my class C { has $.a is rw }; my @a = C.new(a=>1),; @a>>.a.map({ $_++ }).eager; say @a[0].a';
}

{
    @out = ();
    my class C { has $.a is rw }; my @a = C.new(a=>1),; @a».a.map({ $_++ }).eager; out @a[0].a;
    is @out.join('~'), '1', 'my class C { has $.a is rw }; my @a = C.new(a=>1),; @a».a.map({ $_++ }).eager; say @a[0].a';
}

{
    @out = ();
    my @a = [1],[2]; try @a>>[0].map({ $_++ }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[[2] [3]]', 'my @a = [1],[2]; try @a>>[0].map({ $_++ }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = {a=>1},; try @a»<a>.map({ $_++ }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[{a => 2}]', 'my @a = {a=>1},; try @a»<a>.map({ $_++ }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = {a=>1},; try @a».<a>.map({ $_++ }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[{a => 2}]', 'my @a = {a=>1},; try @a».<a>.map({ $_++ }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = {a=>1},; try @a».values.map({ $_ = 3 }).eager; out $!.defined, @a;
    is @out.join('~'), 'True[{a => 1}]', 'my @a = {a=>1},; try @a».values.map({ $_ = 3 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = [1,2],; try @a».list.map({ $_ = 3 }).eager; out $!.defined, @a;
    is @out.join('~'), 'True[[1 2]]', 'my @a = [1,2],; try @a».list.map({ $_ = 3 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a»++.map({ $_ = 7 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[2 3]', 'my @a = 1,2; try @a»++.map({ $_ = 7 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a».self.map({ $_ = 7 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[1 2]', 'my @a = 1,2; try @a».self.map({ $_ = 7 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a».&{ $_ }.map({ $_ = 7 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[1 2]', 'my @a = 1,2; try @a».&{ $_ }.map({ $_ = 7 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (@a «//» 1).map({ $_ = 7 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[1 2]', 'my @a = 1,2; try (@a «//» 1).map({ $_ = 7 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.keys.map({ $_ = 7 }).eager; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try @a.keys.map({ $_ = 7 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my %h = a=>1; try %h.keys.map({ $_ = 7 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.keys.map({ $_ = 7 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h{Any} = a=>1; try %h.keys.map({ $_ = 7 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h{Any} = a=>1; try %h.keys.map({ $_ = 7 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my $x = 1; my %h{Any} = $x=>1; try %h.keys.map({ $_ = 7 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{1 => 1}', 'my $x = 1; my %h{Any} = $x=>1; try %h.keys.map({ $_ = 7 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my $x = 1; try ($x, 2).keys.map({ $_ = 7 }).eager; out $!.defined;
    is @out.join('~'), 'True', 'my $x = 1; try ($x, 2).keys.map({ $_ = 7 }).eager; say $!.defined';
}

{
    @out = ();
    my %h = a=>1; try %h.List.map({ $_ = 7 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.List.map({ $_ = 7 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.Seq.map({ $_ = 7 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a=>1; try %h.Seq.map({ $_ = 7 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.sort.map({ .value = 7 }).eager; out $!.defined, %h;
    is @out.join('~'), 'False{a => 7}', 'my %h = a=>1; try %h.sort.map({ .value = 7 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.list.map({ .value = 7 }).eager; out $!.defined, %h;
    is @out.join('~'), 'False{a => 7}', 'my %h = a=>1; try %h.list.map({ .value = 7 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.sort.map({ .value++ }).eager; out $!.defined, %h;
    is @out.join('~'), 'False{a => 2}', 'my %h = a=>1; try %h.sort.map({ .value++ }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a=>1; try %h.List.map({ .value++ }).eager; out $!.defined, %h;
    is @out.join('~'), 'False{a => 2}', 'my %h = a=>1; try %h.List.map({ .value++ }).eager; say $!.defined, %h';
}

{
    @out = ();
    my @a = 1,2; try @a.kv.first({ $_ = 9; 0 }); out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try @a.kv.first({ $_ = 9; 0 }); say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.map({ $_ }).first({ $_ = 9; 0 }); out $!.defined, @a;
    is @out.join('~'), 'False[9 9]', 'my @a = 1,2; try @a.map({ $_ }).first({ $_ = 9; 0 }); say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.map({ $_ }).grep({ $_ = 9; 0 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 9]', 'my @a = 1,2; try @a.map({ $_ }).grep({ $_ = 9; 0 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.rotor(1).first({ $_ = 9; 0 }); out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try @a.rotor(1).first({ $_ = 9; 0 }); say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (@a Z @a).first({ $_ = 9; 0 }); out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (@a Z @a).first({ $_ = 9; 0 }); say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (gather { take 1 }).first({ $_ = 9; 0 }); out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (gather { take 1 }).first({ $_ = 9; 0 }); say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (gather { take 1 }).grep({ $_ = 9; 0 }).eager; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (gather { take 1 }).grep({ $_ = 9; 0 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (gather { take-rw @a[0] }).grep({ $_ = 9; 0 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 2]', 'my @a = 1,2; try (gather { take-rw @a[0] }).grep({ $_ = 9; 0 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (gather { take-rw @a[0] }).first({ $_ = 9; 0 }); out $!.defined, @a;
    is @out.join('~'), 'False[9 2]', 'my @a = 1,2; try (gather { take-rw @a[0] }).first({ $_ = 9; 0 }); say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (1...*).map({ $_ = 9 })[0]; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (1...*).map({ $_ = 9 })[0]; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (1..*).map({ $_ = 9 })[0]; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (1..*).map({ $_ = 9 })[0]; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (1,1,*+*...*).map({ $_++; $_ })[^3].say; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (1,1,*+*...*).map({ $_++; $_ })[^3].say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (1,1,*+*...*).grep({ $_++; 1 })[^3].say; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try (1,1,*+*...*).grep({ $_++; 1 })[^3].say; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; my $s = gather { take-rw @a[0] }; try $s.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 2]', 'my @a = 1,2; my $s = gather { take-rw @a[0] }; try $s.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; my $s = @a.map({ $_ }); try $s.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 9]', 'my @a = 1,2; my $s = @a.map({ $_ }); try $s.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; my $s = @a.Seq; try $s.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 9]', 'my @a = 1,2; my $s = @a.Seq; try $s.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; my $s = @a.values; try $s.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 9]', 'my @a = 1,2; my $s = @a.values; try $s.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; my $s = @a.sort; try $s.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 9]', 'my @a = 1,2; my $s = @a.sort; try $s.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; my $s = @a.grep(1); try $s.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 2]', 'my @a = 1,2; my $s = @a.grep(1); try $s.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; my $s = @a.reverse; try $s.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'False[9 9]', 'my @a = 1,2; my $s = @a.reverse; try $s.map({ $_ = 9 }).eager; say $!.defined, @a';
}
