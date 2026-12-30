use Test;

# A variable bound to an element that is not there yet, written from a sub or a
# closure through a topic, a loop, `temp`, `let` or an adverb. What each program
# prints is what Rakudo 2026.11 prints.

sub printed(&code) {
    my $*OUT = class { has $.text = ''; method print(*@s) { $!text ~= @s.join; True }; method say(*@s) { self.print(@s.map(*.gist).join ~ "\n") }; method nl-out { "\n" }; method flush { True } }.new;
    code();
    $*OUT.text.trim.lines.join('|')
}

plan 41;

is printed({ my %h; my $x := %h<k>; my sub s { given $x { $_ = 5 } }; s(); s(); $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; sub s { given $x { $_ = 5 } }; s(); s(); $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, %h }),
    q[6{k => 6}], q[my $x := %h<k>; sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s($v) { for $x <-> $y { $y++ }; $x = $v }; s(4); s(6); say $x, %h }),
    q[6{k => 6}], q[my $x := %h<k>; sub s($v) { for $x <-> $y { $y++ }; $x = $v }; s(4); s(6); say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s($v) { $_ = 5 with $x; $x = $v }; s(4); s(6); say $x, %h }),
    q[6{k => 6}], q[my $x := %h<k>; sub s($v) { $_ = 5 with $x; $x = $v }; s(4); s(6); say $x, %h];
is printed({ my @a; my $x := @a[1]; my sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, @a }),
    q[6[(Any) 6]], q[my $x := @a[1]; sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, @a];
is printed({ my %h; my $x := %h<a><b>; my sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, %h }),
    q[6{a => {b => 6}}], q[my $x := %h<a><b>; sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, %h];
is printed({ my Int %h; my $x := %h<k>; my sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, %h }),
    q[6{k => 6}], q[my $x := %h<k>; sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, %h];
is printed({ my %h is default(4); my $x := %h<k>; my sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, %h }),
    q[6{k => 6}], q[my $x := %h<k>; sub s($v) { for $x { $_ = 5 }; $x = $v }; s(4); s(6); say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s { given $x { $_ = 5 }; given $x { $_ = 6 } }; s(); say $x, %h; s(); $x = 77; say $x, %h }),
    q[6{k => 6}|77{k => 77}], q[my $x := %h<k>; sub s { given $x { $_ = 5 }; given $x { $_ = 6 } }; s(); say $x, %h; s(); $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my $c = { given $x { $_ = 5 } }; $c(); $c(); $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; my $c = { given $x { $_ = 5 } }; $c(); $c(); $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my class A { method m { given $x { $_ = 5 } } }; A.m; A.m; $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; class A { method m { given $x { $_ = 5 } } }; A.m; A.m; $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s { given $x { $_ = 5 } }; s(); $x = 6; s(); $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; sub s { given $x { $_ = 5 } }; s(); $x = 6; s(); $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s { $x = 5; given $x { $_ = 6 } }; s(); s(); $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; sub s { $x = 5; given $x { $_ = 6 } }; s(); s(); $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s { my $r := $x; $r = 5 }; s(); s(); $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; sub s { my $r := $x; $r = 5 }; s(); s(); $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub t($r is rw) { $r = 5 }; my sub s { t($x) }; s(); s(); $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; sub t($r is rw) { $r = 5 }; sub s { t($x) }; s(); s(); $x = 77; say $x, %h];
is printed({ my %h is default(4); my $x := %h<k>; my $c = { temp $x = 5 }; $c(); say $x, %h; $x = 3; say %h }),
    q[4{k => 4}|{k => 3}], q[my $x := %h<k>; my $c = { temp $x = 5 }; $c(); say $x, %h; $x = 3; say %h];
is printed({ my %h is default(4); my $x := %h<k>; my $c = { let $x = 5; False }; $c(); say $x, %h; $x = 3; say %h }),
    q[5{k => 5}|{k => 3}], q[my $x := %h<k>; my $c = { let $x = 5; False }; $c(); say $x, %h; $x = 3; say %h];
is printed({ my %h is default(4); my $x := %h<k>; my $c = { let $x = 5; True }; $c(); say $x, %h; $x = 3; say %h }),
    q[5{k => 5}|{k => 3}], q[my $x := %h<k>; my $c = { let $x = 5; True }; $c(); say $x, %h; $x = 3; say %h];
is printed({ my @a is default(3); my $x := @a[1]; my $c = { temp $x = 5 }; $c(); say $x, @a.elems; $x = 7; say @a }),
    q[32|[3 7]], q[my $x := @a[1]; my $c = { temp $x = 5 }; $c(); say $x, @a.elems; $x = 7; say @a];
is printed({ my %h; my $x := %h<k>; my $c = { temp $x = 5; say %h }; $c(); say $x; $x = 3; say %h }),
    q[{k => 5}|(Any)|{k => 3}], q[my $x := %h<k>; my $c = { temp $x = 5; say %h }; $c(); say $x; $x = 3; say %h];
is printed({ my %h; my $x := %h<k>; %h<k> = 1; my sub s { $x<a>:delete }; say s(); say $x, %h }),
    q[Nil|(Any){k => 1}], q[my $x := %h<k>; %h<k> = 1; sub s { $x<a>:delete }; say s(); say $x, %h];
is printed({ my %h; my $x := %h<k>; %h<k> = 1; my sub s { $x<a>:exists }; say s(); say $x, %h }),
    q[False|(Any){k => 1}], q[my $x := %h<k>; %h<k> = 1; sub s { $x<a>:exists }; say s(); say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s { $x<a>:delete }; say s(); say $x, %h }),
    q[Nil|(Any){}], q[my $x := %h<k>; sub s { $x<a>:delete }; say s(); say $x, %h];
is printed({ my %h; my $x := %h<k>; %h<k> = {a=>1}; my sub s { $x<a>:delete }; say s(); say $x, %h }),
    q[Nil|(Any){k => {a => 1}}], q[my $x := %h<k>; %h<k> = {a=>1}; sub s { $x<a>:delete }; say s(); say $x, %h];
is printed({ my @a; my $x := @a[1]; @a[1] = 1; my sub s { $x[0]:delete }; say s(); say $x, @a }),
    q[Nil|(Any)[(Any) 1]], q[my $x := @a[1]; @a[1] = 1; sub s { $x[0]:delete }; say s(); say $x, @a];
is printed({ my $h; my $x := $h<k>[1]; my @c = (1..2).map({ -> { $x ,= 5 } }); .() for @c; say $x.elems; say $h<k>[1] =:= $x }),
    q[2|True], q[my $x := $h<k>[1]; my @c = (1..2).map({ -> { $x ,= 5 } }); .() for @c; say $x.elems; say $h<k>[1] =:= $x];
is printed({ my %h; my $x := %h<k>; my $c = { $x ,= 5 }; $c(); say $x; $c(); say $x.elems; say %h<k>.elems }),
    q[(() 5)|2|2], q[my $x := %h<k>; my $c = { $x ,= 5 }; $c(); say $x; $c(); say $x.elems; say %h<k>.elems];
is printed({ my %h; my $x := %h<k>; my sub s { given $x { $_ = 5 } }; s(); s(); say $x, %h; %h<k> = 8; say $x }),
    q[5{k => 5}|8], q[my $x := %h<k>; sub s { given $x { $_ = 5 } }; s(); s(); say $x, %h; %h<k> = 8; say $x];
is printed({ my %h; my $x := %h<k>; my sub s { given $x { $_ = 5 } }; s(); %h<k> = 8; say $x; $x = 9; say %h }),
    q[8|{k => 9}], q[my $x := %h<k>; sub s { given $x { $_ = 5 } }; s(); %h<k> = 8; say $x; $x = 9; say %h];
is printed({ my %h; my $x := %h<k>; my sub s { given $x { $_ = 5 } }; s(); $x = 6; given $x { $_ = 5 }; $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; sub s { given $x { $_ = 5 } }; s(); $x = 6; given $x { $_ = 5 }; $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s { given $x { $_ = 5 } }; $x = 6; s(); $x = 77; say $x, %h }),
    q[77{k => 77}], q[my $x := %h<k>; sub s { given $x { $_ = 5 } }; $x = 6; s(); $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s { given $x { .say } }; $x = 6; s(); $x = 77; say $x, %h }),
    q[6|77{k => 77}], q[my $x := %h<k>; sub s { given $x { .say } }; $x = 6; s(); $x = 77; say $x, %h];
is printed({ my %h; my $x := %h<k>; my sub s { given $x { $_ = 5 } }; my sub r { say $x }; s(); r(); s(); r(); $x = 77; say $x, %h }),
    q[5|5|77{k => 77}], q[my $x := %h<k>; sub s { given $x { $_ = 5 } }; sub r { say $x }; s(); r(); s(); r(); $x = 77; say $x, %h];
is printed({ my %h is default(4); my $x := %h<k>; { temp $x = 5 }; say $x, %h; $x = 3; say %h }),
    q[4{k => 4}|{k => 3}], q[my $x := %h<k>; { temp $x = 5 }; say $x, %h; $x = 3; say %h];
is printed({ my %h is default(4); my $x := %h<k>; my sub c { temp $x = 5 }; c(); say $x; $x = 3; say %h }),
    q[4|{k => 3}], q[my $x := %h<k>; sub c { temp $x = 5 }; c(); say $x; $x = 3; say %h];
is printed({ my %h is default(4); my $x := %h<k>; my $c = { temp $x = 5; say $x }; $c(); say %h }),
    q[5|{k => 4}], q[my $x := %h<k>; my $c = { temp $x = 5; say $x }; $c(); say %h];
is printed({ my %h is default(4); my $x := %h<k>; my $c = { temp $x; $x = 5; say $x }; $c(); say %h }),
    q[5|{k => 4}], q[my $x := %h<k>; my $c = { temp $x; $x = 5; say $x }; $c(); say %h];
is printed({ my %h; my $x := %h<k>; my $c = { temp $x = 5; say $x }; $c(); say %h; $x = 6; say %h }),
    q[5|{k => (Any)}|{k => 6}], q[my $x := %h<k>; my $c = { temp $x = 5; say $x }; $c(); say %h; $x = 6; say %h];
is printed({ my Int %h; my $x := %h<k>; my $c = { temp $x = 5; say $x }; $c(); say %h; $x = 6; say %h }),
    q[5|{k => (Int)}|{k => 6}], q[my $x := %h<k>; my $c = { temp $x = 5; say $x }; $c(); say %h; $x = 6; say %h];
is printed({ my Int %h is default(4); my $x := %h<k>; my $c = { temp $x = 5; say $x }; $c(); say %h; $x = 6; say %h }),
    q[5|{k => 4}|{k => 6}], q[my $x := %h<k>; my $c = { temp $x = 5; say $x }; $c(); say %h; $x = 6; say %h];
is printed({ my @a is default(4); my $x := @a[1]; my $c = { let $x = 5; die 1 }; try $c(); say $x; $x = 6; say @a }),
    q[4|[4 6]], q[my $x := @a[1]; my $c = { let $x = 5; die 1 }; try $c(); say $x; $x = 6; say @a];
