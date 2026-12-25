use Test;

# A store below a level that is an object hash files the key as an object (#24002).
plan 30;

is (do { my @GOT; my %h{Int}; %h{1}{2}{3} = 5; @GOT.push: (%h.keys[0].^name, " ", %h{1}:exists).gist; @GOT.join("|") }).raku,
    Q｢"(Int   True)"｣;
is (do { my @GOT; my %h{Int}; %h{1}{2}{3} = 5; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => 5}})"｣;
is (do { my @GOT; my %h{Int}; %h{1}[0][1] = 5; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$[[Any, 5],])"｣;
is (do { my @GOT; my %h{Int}; %h{1}{2}{3}++; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => 1}})"｣;
is (do { my @GOT; my %h{Int}; %h{1}{2}{3} += 4; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => 4}})"｣;
is (do { my @GOT; my %h{Int}; %h{1}{2}{3}.push(4); @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => \$[4]}})"｣;
is (do { my @GOT; my %h{Int}; %h{1}{2}{3}{4} = 4; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => \$\{\"4\" => 4}}})"｣;
is (do { my @GOT; my %h{Int}; my $b = 1; %h{1}{2}{3} := $b; $b = 4; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => 4}})"｣;
is (do { my @GOT; my %h{Int}; %h{1}{2} = 5; %h{1}{3}{4} = 6; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => 5, \"3\" => \$\{\"4\" => 6}})"｣;
is (do { my @GOT; my %h{Int}; my $r := %h; $r{1}{2}{3} = 5; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => 5}})"｣;
is (do { my @GOT; class O { has %.h{Int}; method m { %!h{1}{2}{3} = 5 } }; my $o = O.new; $o.m; @GOT.push: ($o.h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => 5}})"｣;
is (do { my @GOT; class O2 { has %.h{Int} }; my $o = O2.new; $o.h{1}{2}{3} = 5; @GOT.push: ($o.h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => 5}})"｣;
is (do { my @GOT; my %h{Any}; %h{1.5}{2}{3} = 5; @GOT.push: (%h.keys[0].^name).gist; @GOT.join("|") }).raku,
    Q｢"Rat"｣;
is (do { my @GOT; my %h{Int}; try %h<a>{2}{3} = 5; @GOT.push: ($!.^name).gist; @GOT.push: (%h.elems).gist; @GOT.join("|") }).raku,
    Q｢"X::TypeCheck::Binding::Parameter|0"｣;
is (do { my @GOT; my %h{Int}; my &f = { %h{1}{2}{3} = 5 }; f(); @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{\"2\" => \$\{\"3\" => 5}})"｣;
is (do { my @GOT; my %h{Int}; %h{1}<a><b> //= 5; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 1 => \$\{:a(\$\{:b(5)})})"｣;
is (do { my @GOT; my %h{Int}; %h{1}{2}{3}:delete; @GOT.push: (%h.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int})"｣;
is (do { my @GOT; my %h{Int}; my %i{Int}; %h{1} = %i; %h{1}{2}{3} = 5; @GOT.push: (%i.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 2 => \$\{\"3\" => 5})"｣;
is (do { my @GOT; my %h; my %i{Int}; %h<a> = %i; %h<a>{2}{3} = 5; @GOT.push: (%i.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 2 => \$\{\"3\" => 5})"｣;
is (do { my @GOT; my @a; my %i{Int}; @a[0] = %i; @a[0]{2}{3} = 5; @GOT.push: (%i.raku).gist; @GOT.join("|") }).raku,
    Q｢"(my Any \%\{Int} = 2 => \$\{\"3\" => 5})"｣;
is (do { my @GOT; my %h{Int}; %h{1}{2}{3} = 5; %h{1}{2}{4} = 6; @GOT.push: (%h{1}{2}.elems, %h.elems).gist; @GOT.join("|") }).raku,
    Q｢"(2 1)"｣;
is (do { my @GOT; my $a = Int; my $b := $a; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; @GOT.push: (Int =:= Int).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a = Int; @GOT.push: ($a =:= Int).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my @a = 1, 2, 3; @a.first(* > 1) = 99; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 99 3]"｣;
is (do { my @GOT; my @a = Int, Int; @GOT.push: (@a[0] =:= @a[1]).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my @a = Int, Int; @GOT.push: (@a[0] =:= @a[0]).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a; my $b; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a = 5; my $b = 5; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my @a = 1, 2, 3; @a.first(* > 1, :!end) = 99; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 99 3]"｣;
