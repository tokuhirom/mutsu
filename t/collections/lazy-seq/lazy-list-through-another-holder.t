use Test;

# An endless list stored through one holder of an array (an `is rw` answer, an `@`
# parameter, a `:=` name, a `$` variable) makes the array lazy for every holder
# (#23822). Expected values from rakudo.

plan 51;

sub e(&c) { my $r = try c(); $! ?? $!.^name !! ~$r }

{ my @a; sub l() is rw { @a }; l() = 1..Inf; is e({ @a[3] }), '4', 'row 1'; is e({ @a.is-lazy }), 'True', 'row 2' }
{ my @a; sub l() is rw { @a }; l() = (1...*); is e({ @a[3] }), '4', 'row 3'; is e({ @a[^3].raku }), '(1, 2, 3)', 'row 4' }
{ my @b; sub f(@p) { @p = 5..Inf }; f(@b); is e({ @b.is-lazy }), 'True', 'row 5'; is e({ @b[2] }), '7', 'row 6' }
{ my @b; sub f(@p) { @p = 5..Inf }; f(@b); is e({ @b.elems }), 'X::Cannot::Lazy', 'row 7'; is e({ @b.gist }), '[...]', 'row 8'; is e({ @b.shift }), '5', 'row 9'; is e({ @b[0] }), '6', 'row 10' }
{ my @b; my @c := @b; @c = 1..*; is e({ @b[4] }), '5', 'row 11'; is e({ @c[4] }), '5', 'row 12'; is e({ @b.is-lazy }), 'True', 'row 13' }
{ my @b; my $s = @b; @b = 1..*; is e({ $s[4] }), '5', 'row 16'; is e({ $s.is-lazy }), 'True', 'row 17' }
{ my @b; my $s = @b; @b = 1..*; @b = 1,2; is e({ $s.is-lazy }), 'False', 'row 18'; is e({ $s.elems }), '2', 'row 19' }
{ class C { has @.a is rw }; my $o = C.new; $o.a = 1..Inf; is e({ $o.a[3] }), '4', 'row 20'; is e({ $o.a.is-lazy }), 'True', 'row 21' }
{ class D { has @.a; method s { @!a = 1..Inf }; method g { @!a[5] } }; my $o = D.new; $o.s; is e({ $o.g }), '6', 'row 22'; is e({ $o.a.is-lazy }), 'True', 'row 23' }
{ my @b; my &f = { @b = 1..Inf }; f(); is e({ @b[3] }), '4', 'row 24'; is e({ @b.is-lazy }), 'True', 'row 25' }
{ my \b = my @a; b = 1..Inf; is e({ @a[3] }), '4', 'row 26'; is e({ b[3] }), '4', 'row 27'; is e({ @a.is-lazy }), 'True', 'row 28' }
{ my @a; my $c := \(@a); $c[0] = 1..Inf; is e({ @a[3] }), '4', 'row 29' }
{ my @a = 1..Inf; my @c := @a; @c[2]; is e({ @a.is-lazy }), 'True', 'row 30'; @c = (3,4); is e({ @a.is-lazy }), 'False', 'row 31'; is e({ @a.elems }), '2', 'row 32' }
{ my %h; %h<a> = []; my $x = %h<a>; my @z := %h<a>; @z = 1..Inf; is e({ $x[2] }), '3', 'row 33'; is e({ %h<a>.is-lazy }), 'True', 'row 34' }
{ my @a; sub l() is rw { @a }; l() = gather { take $_ for 1..5 }; is e({ @a.raku }), '[1, 2, 3, 4, 5]', 'row 35'; l() = lazy gather { take $_ for 1..5 }; is e({ @a.is-lazy }), 'True', 'row 36'; is e({ @a[1] }), '2', 'row 37'; is e({ @a.elems }), 'X::Cannot::Lazy', 'row 38' }
{ my @a; my @b = (@a, 1); @b[0] = 1..Inf; is e({ @b[0].WHAT.raku }), 'Range', 'row 39' }
{ my @a; sub f(@p) { @p = 1..Inf; @p[3] }; is e({ f(@a) }), '4', 'row 40'; is e({ my $n = 0; (last if $n++ > 2) for @a; $n }), '4', 'row 41' ; is e({ @a.push(3) }), 'X::Cannot::Lazy', 'row 42'; is e({ @a.head(3).raku }), '(1, 2, 3).Seq', 'row 43'; is e({ @a.map(* * 2)[3] }), '8', 'row 44' }

# What is not lazy is read when it is stored.
{ my @a; sub l() is rw { @a }; l() = gather { take $_ for 1..5 }; is @a.raku, '[1, 2, 3, 4, 5]', 'a finite list, 43'; }
{ my @a; sub l() is rw { @a }; l() = (1..5).map(* * 2); is @a.raku, '[2, 4, 6, 8, 10]', 'a finite list, 44'; }
{ my @a; sub f(@p) { @p = gather { take $_ for 1..5 } }; f(@a); is @a.raku, '[1, 2, 3, 4, 5]', 'a finite list, 45'; }
{ class A { has @.a is rw }; my $o = A.new; $o.a = gather { take $_ for 1..5 }; is $o.a.raku, '[1, 2, 3, 4, 5]', 'a finite list, 46' }
{ my %h; sub l() is rw { %h }; l() = gather { take $_ => 1 for 1..2 }; is %h.raku, '{"1" => 1, "2" => 1}', 'a finite list, 47'; }
{ my \b = my @a; b = gather { take $_ for 1..5 }; is @a.raku, '[1, 2, 3, 4, 5]', 'a finite list, 48'; }
{ my @a; sub l() is rw { @a }; l() = 1, 2; is @a.raku, '[1, 2]', 'a finite list, 49'; l() = (1,2).Seq; is @a.raku, '[1, 2]', 'a finite list, 50'; my $s = (3,4).Seq; l() = $s; is @a.raku, '[(3, 4).Seq,]', 'a finite list, 51'; }
