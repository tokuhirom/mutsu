unit module BlockContainers;

# Each sub runs a block with an `@a` of its own, then uses the file's `@a`.
my @a = 30, 40;
our sub state() is export { @a.raku }
our sub reset() is export { @a = 30, 40 }

our sub m0 { do { my @a = 51, 52; @a.=reverse }; @a.push(4); 1 }
our sub m1 { do { my @a := [5]; @a[1]++ }; @a = 5, 6; 1 }
our sub m2 { do { my Int @a = 1, 2; @a.push(7) }; @a.=reverse; 1 }
our sub m3 { do { my @a = 51; @a.push(3) }; @a[2;0] = 1; 1 }
our sub m4 { do { my @a = 51; @a[2;0] = 1 }; 1 }
our sub m5 { do { my Int @a = 1, 2; @a[2;0] = 1 }; @a[0] = 3; 1 }
our sub m6 { do { my @a = 9; @a = 8, 7; @a[0] }; start { 1 }.result; @a[1]++; 1 }
our sub m7 { do { my @a = 5, 6; 1 }; @a.push(4); 1 }
our sub m8 { my $r = do { my @a = 51, 52; @a.=reverse }; start { 1 }.result; @a[1]++; 1 }
our sub m9 { my $r = do { my @a := [5]; @a[1]++ }; @a.push(4); 1 }
our sub m10 { my $r = do { my Int @a = 1, 2; @a.push(7) }; @a = 5, 6; 1 }
our sub m11 { my $r = do { my @a = 51; @a.push(3) }; @a.=reverse; 1 }
our sub m12 { my $r = do { my @a = 51; @a[2;0] = 1 }; @a[2;0] = 1; 1 }
our sub m13 { my $r = do { my Int @a = 1, 2; @a[2;0] = 1 }; 1 }
our sub m14 { my $r = do { my @a = 9; @a = 8, 7; @a[0] }; @a[0] = 3; 1 }
our sub m15 { my $r = do { my @a = 5, 6; 1 }; start { 1 }.result; @a[1]++; 1 }
our sub m16 { { my @a = 51, 52; @a.=reverse }; @a[0] = 3; 1 }
our sub m17 { { my @a := [5]; @a[1]++ }; start { 1 }.result; @a[1]++; 1 }
our sub m18 { { my Int @a = 1, 2; @a.push(7) }; @a.push(4); 1 }
our sub m19 { { my @a = 51; @a.push(3) }; @a = 5, 6; 1 }
our sub m20 { { my @a = 51; @a[2;0] = 1 }; @a.=reverse; 1 }
our sub m21 { { my Int @a = 1, 2; @a[2;0] = 1 }; @a[2;0] = 1; 1 }
our sub m22 { { my @a = 9; @a = 8, 7; @a[0] }; 1 }
our sub m23 { { my @a = 5, 6; 1 }; @a[0] = 3; 1 }
our sub m24 { if 1 { my @a = 51, 52; @a.=reverse }; 1 }
our sub m25 { if 1 { my @a := [5]; @a[1]++ }; @a[0] = 3; 1 }
our sub m26 { if 1 { my Int @a = 1, 2; @a.push(7) }; start { 1 }.result; @a[1]++; 1 }
our sub m27 { if 1 { my @a = 51; @a.push(3) }; @a.push(4); 1 }
our sub m28 { if 1 { my @a = 51; @a[2;0] = 1 }; @a = 5, 6; 1 }
our sub m29 { if 1 { my Int @a = 1, 2; @a[2;0] = 1 }; @a.=reverse; 1 }
our sub m30 { if 1 { my @a = 9; @a = 8, 7; @a[0] }; @a[2;0] = 1; 1 }
our sub m31 { if 1 { my @a = 5, 6; 1 }; 1 }
our sub m32 { for 1, 2 { my @a = 51, 52; @a.=reverse }; @a[2;0] = 1; 1 }
our sub m33 { for 1, 2 { my @a := [5]; @a[1]++ }; 1 }
our sub m34 { for 1, 2 { my Int @a = 1, 2; @a.push(7) }; @a[0] = 3; 1 }
our sub m35 { for 1, 2 { my @a = 51; @a.push(3) }; start { 1 }.result; @a[1]++; 1 }
our sub m36 { for 1, 2 { my @a = 51; @a[2;0] = 1 }; @a.push(4); 1 }
our sub m37 { for 1, 2 { my Int @a = 1, 2; @a[2;0] = 1 }; @a = 5, 6; 1 }
our sub m38 { for 1, 2 { my @a = 9; @a = 8, 7; @a[0] }; @a.=reverse; 1 }
our sub m39 { for 1, 2 { my @a = 5, 6; 1 }; @a[2;0] = 1; 1 }
our sub m40 { (1, 2).map({ my @a = 51, 52; @a.=reverse; 1 }).eager; @a.=reverse; 1 }
our sub m41 { (1, 2).map({ my @a := [5]; @a[1]++; 1 }).eager; @a[2;0] = 1; 1 }
our sub m42 { (1, 2).map({ my Int @a = 1, 2; @a.push(7); 1 }).eager; 1 }
our sub m43 { (1, 2).map({ my @a = 51; @a.push(3); 1 }).eager; @a[0] = 3; 1 }
our sub m44 { (1, 2).map({ my @a = 51; @a[2;0] = 1; 1 }).eager; start { 1 }.result; @a[1]++; 1 }
our sub m45 { (1, 2).map({ my Int @a = 1, 2; @a[2;0] = 1; 1 }).eager; @a.push(4); 1 }
our sub m46 { (1, 2).map({ my @a = 9; @a = 8, 7; @a[0]; 1 }).eager; @a = 5, 6; 1 }
our sub m47 { (1, 2).map({ my @a = 5, 6; 1 }).eager; @a.=reverse; 1 }
our sub m48 { try { my @a = 51, 52; @a.=reverse }; @a = 5, 6; 1 }
our sub m49 { try { my @a := [5]; @a[1]++ }; @a.=reverse; 1 }
our sub m50 { try { my Int @a = 1, 2; @a.push(7) }; @a[2;0] = 1; 1 }
our sub m51 { try { my @a = 51; @a.push(3) }; 1 }
our sub m52 { try { my @a = 51; @a[2;0] = 1 }; @a[0] = 3; 1 }
our sub m53 { try { my Int @a = 1, 2; @a[2;0] = 1 }; start { 1 }.result; @a[1]++; 1 }
our sub m54 { try { my @a = 9; @a = 8, 7; @a[0] }; @a.push(4); 1 }
our sub m55 { try { my @a = 5, 6; 1 }; @a = 5, 6; 1 }
our sub m56 { my $s = "{ my @a = 51, 52; @a.=reverse; 1 }"; @a.push(4); 1 }
our sub m57 { my $s = "{ my @a := [5]; @a[1]++; 1 }"; @a = 5, 6; 1 }
our sub m58 { my $s = "{ my Int @a = 1, 2; @a.push(7); 1 }"; @a.=reverse; 1 }
our sub m59 { my $s = "{ my @a = 51; @a.push(3); 1 }"; @a[2;0] = 1; 1 }
our sub m60 { my $s = "{ my @a = 51; @a[2;0] = 1; 1 }"; 1 }
our sub m61 { my $s = "{ my Int @a = 1, 2; @a[2;0] = 1; 1 }"; @a[0] = 3; 1 }
our sub m62 { my $s = "{ my @a = 9; @a = 8, 7; @a[0]; 1 }"; start { 1 }.result; @a[1]++; 1 }
our sub m63 { my $s = "{ my @a = 5, 6; 1 }"; @a.push(4); 1 }
our sub m64 { { do { my @a = 51, 52; @a.=reverse }; 1 }; start { 1 }.result; @a[1]++; 1 }
our sub m65 { { do { my @a := [5]; @a[1]++ }; 1 }; @a.push(4); 1 }
our sub m66 { { do { my Int @a = 1, 2; @a.push(7) }; 1 }; @a = 5, 6; 1 }
our sub m67 { { do { my @a = 51; @a.push(3) }; 1 }; @a.=reverse; 1 }
our sub m68 { { do { my @a = 51; @a[2;0] = 1 }; 1 }; @a[2;0] = 1; 1 }
our sub m69 { { do { my Int @a = 1, 2; @a[2;0] = 1 }; 1 }; 1 }
our sub m70 { { do { my @a = 9; @a = 8, 7; @a[0] }; 1 }; @a[0] = 3; 1 }
our sub m71 { { do { my @a = 5, 6; 1 }; 1 }; start { 1 }.result; @a[1]++; 1 }
our sub m72 { given 1 { my @a = 51, 52; @a.=reverse }; @a[0] = 3; 1 }
our sub m73 { given 1 { my @a := [5]; @a[1]++ }; start { 1 }.result; @a[1]++; 1 }
our sub m74 { given 1 { my Int @a = 1, 2; @a.push(7) }; @a.push(4); 1 }
our sub m75 { given 1 { my @a = 51; @a.push(3) }; @a = 5, 6; 1 }
our sub m76 { given 1 { my @a = 51; @a[2;0] = 1 }; @a.=reverse; 1 }
our sub m77 { given 1 { my Int @a = 1, 2; @a[2;0] = 1 }; @a[2;0] = 1; 1 }
our sub m78 { given 1 { my @a = 9; @a = 8, 7; @a[0] }; 1 }
our sub m79 { given 1 { my @a = 5, 6; 1 }; @a[0] = 3; 1 }
our sub m80 { my $w = 0; while $w++ < 2 { my @a = 51, 52; @a.=reverse }; 1 }
our sub m81 { my $w = 0; while $w++ < 2 { my @a := [5]; @a[1]++ }; @a[0] = 3; 1 }
our sub m82 { my $w = 0; while $w++ < 2 { my Int @a = 1, 2; @a.push(7) }; start { 1 }.result; @a[1]++; 1 }
our sub m83 { my $w = 0; while $w++ < 2 { my @a = 51; @a.push(3) }; @a.push(4); 1 }
our sub m84 { my $w = 0; while $w++ < 2 { my @a = 51; @a[2;0] = 1 }; @a = 5, 6; 1 }
our sub m85 { my $w = 0; while $w++ < 2 { my Int @a = 1, 2; @a[2;0] = 1 }; @a.=reverse; 1 }
our sub m86 { my $w = 0; while $w++ < 2 { my @a = 9; @a = 8, 7; @a[0] }; @a[2;0] = 1; 1 }
our sub m87 { my $w = 0; while $w++ < 2 { my @a = 5, 6; 1 }; 1 }

our sub module-subs() is export {
    &m0, &m1, &m2, &m3, &m4, &m5, &m6, &m7,
    &m8, &m9, &m10, &m11, &m12, &m13, &m14, &m15,
    &m16, &m17, &m18, &m19, &m20, &m21, &m22, &m23,
    &m24, &m25, &m26, &m27, &m28, &m29, &m30, &m31,
    &m32, &m33, &m34, &m35, &m36, &m37, &m38, &m39,
    &m40, &m41, &m42, &m43, &m44, &m45, &m46, &m47,
    &m48, &m49, &m50, &m51, &m52, &m53, &m54, &m55,
    &m56, &m57, &m58, &m59, &m60, &m61, &m62, &m63,
    &m64, &m65, &m66, &m67, &m68, &m69, &m70, &m71,
    &m72, &m73, &m74, &m75, &m76, &m77, &m78, &m79,
    &m80, &m81, &m82, &m83, &m84, &m85, &m86, &m87
}
