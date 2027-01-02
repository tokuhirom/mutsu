# Containers of a module with a type, a shape or a default, assigned as a whole
# from its routines.
unit module AssignedContainers;
my Int @a = 1,2; my int @n = 1,2; my Int %h = a=>1; my @d is default(7) = 1; my @s[3] = 1,2,3; my %b is BagHash; my %dh is default(3);
our Int @oa = 1,2; our Int %oh = a=>1;
sub t(&c) { my $r = try c(); $! ?? "X:" ~ $!.^name !! $r.raku }
sub r1 is export { t { @a = 3, 4; @a.push(5); @a } }
sub r2 is export { t { @a = "x", 4; @a } }
sub r3 is export { t { @a = 3, 4; @a.push("x"); @a } }
sub r4 is export { @n = 3, 4; t { @n.push("q"); @n } }
sub r5 is export { @n = 3, 4; @n.raku ~ @n.^name }
sub r6 is export { %h = b => 2; t { %h<c> = "x"; %h } }
sub r7 is export { t { %h = b => "s"; %h } }
sub r8 is export { @d = 4; @d[3] = 1; @d.raku ~ @d[2].raku }
sub r9 is export { @s = 7,8,9; t { @s[3] = 1; @s } }
sub r10 is export { @s = 7,8; @s.raku }
sub r11 is export { %b = <a a b>; %b.raku.comb.sort.join }
sub r12 is export { %dh = a => 1; %dh<zz> }
sub r13 is export { @oa = 3; t { @oa.push("x"); @oa } }
sub r14 is export { %oh = b => 3; t { %oh<x> = "x"; %oh } }
sub r15 is export { my $r = (@a = 3, 4); t { $r.push("x"); @a } }
sub r16 is export { (%h = b => 2); t { %h<c> = "x"; %h } }
sub r17 is export { @a .= map(* + 1); t { @a.push("x") } }
sub r18 is export { %h .= map({ $_ }); t { %h<q> = "x" } }
sub r19 is export { (@s = 7,8).raku }
sub r20 is export { @d = (); @d[0].raku }
sub r21 is export { @a[0]++; @a[9] = 3; @a.raku }
sub r22 is export { %h<new>++; %h<new> += 2; %h.^name }
sub r23 is export { @a = Nil; @a.raku }
sub r24 is export { @a = (); @a[1] = 4; @a.raku }
my %k{Int}; our %ok{Rat};
sub r25 is export { %k = 2 => 1; %k{3}++; %k.raku }
sub r26 is export { %ok = 1.5 => 1; %ok{2.5}++; %ok{2.5} += 2; %ok.raku }
sub r27 is export { { temp %k = 9 => 9; }; %k.raku }
sub r28 is export { { temp @a = 9; }; @a.raku }
sub r29 is export { t { %h := my Int %z = a => 4; %h<b> = 2; %h } }
sub r30 is export { t { %h := my %z = a => 1; %h } }
sub r31 is export { @n = Nil; 1 }
