unit module SharedContainers;

# The same subs over a variable of the file, of a package body and an `our` one.

my @a = 30, 40;
my %h = a => 1;
our sub shown() { @a.raku ~ %h.sort.map({ .key ~ .value.raku }).join(" ") }
our sub reset() { @a = 30, 40; %h = a => 1 }
our sub typed() { my Int @a = 1, 2; my Int %h = a => 1; 1 }
our sub m0 { @a.push(4); 1 }
our sub m1 { @a[0] = 3; 1 }
our sub m2 { @a[0]++; 1 }
our sub m3 { @a[1] += 3; 1 }
our sub m4 { @a.pop; 1 }
our sub m5 { @a.shift; 1 }
our sub m6 { @a.unshift(7); 1 }
our sub m7 { @a.append(7, 8); 1 }
our sub m8 { @a.prepend(7, 8); 1 }
our sub m9 { @a.splice(0, 1, 9); 1 }
our sub m10 { push @a, 4; 1 }
our sub m11 { @a = @a.reverse; 1 }
our sub m12 { @a.=sort(-*); 1 }
our sub m13 { @a[0, 1] = 8, 9; 1 }
our sub m14 { @a[0] := 5; 1 }
our sub m15 { @a[2][1] = 5; 1 }
our sub m16 { @a[3] //= 5; 1 }
our sub m17 { @a[2;1] = 6; 1 }
our sub m18 { for ^300 { @a[0] = $_ }; 1 }
our sub m19 { for ^300 { @a[0] += 2; @a[1]-- }; 1 }
our sub m20 { my $i = 0; while $i < 300 { @a[$i % 2] = $i; $i++ }; 1 }
our sub m21 { for ^20 { @a.push($_) }; @a.pop for ^10; 1 }
our sub m22 { start { @a[1] = 9; @a.push(5) }.result; 1 }
our sub m23 { (1, 2).map({ @a[$_ - 1] = $_; @a.push(6) }).eager; 1 }
our sub m24 { %h<a> = 3; 1 }
our sub m25 { %h<b>++; 1 }
our sub m26 { %h<a>:delete; 1 }
our sub m27 { %h.push((c => 4)); 1 }
our sub m28 { %h<x><y> = 4; 1 }
our sub m29 { %h = q => 1; 1 }
our sub m30 { %h<a b> = 7, 8; 1 }
our sub m31 { %h<k>.push(7); 1 }
our sub m32 { %h<n> //= 3; %h<p> := 4; 1 }
our sub m33 { for ^300 { %h{$_ % 3}++; %h<a> = $_ }; 1 }
our sub m34 { start { %h<s> = 9 }.result; 1 }
our sub m35 { %h<x>.push(1); %h<x>.pop; %h{1;2} = 3; 1 }
our sub subs() { &m0, &m1, &m2, &m3, &m4, &m5, &m6, &m7, &m8, &m9, &m10, &m11, &m12, &m13, &m14, &m15, &m16, &m17, &m18, &m19, &m20, &m21, &m22, &m23, &m24, &m25, &m26, &m27, &m28, &m29, &m30, &m31, &m32, &m33, &m34, &m35 }

module InPackage {
    my @a = 30, 40;
    my %h = a => 1;
    our sub shown() { @a.raku ~ %h.sort.map({ .key ~ .value.raku }).join(" ") }
    our sub reset() { @a = 30, 40; %h = a => 1 }
    our sub typed() { my Int @a = 1, 2; my Int %h = a => 1; 1 }
    our sub m0 { @a.push(4); 1 }
    our sub m1 { @a[0] = 3; 1 }
    our sub m2 { @a[0]++; 1 }
    our sub m3 { @a[1] += 3; 1 }
    our sub m4 { @a.pop; 1 }
    our sub m5 { @a.shift; 1 }
    our sub m6 { @a.unshift(7); 1 }
    our sub m7 { @a.append(7, 8); 1 }
    our sub m8 { @a.prepend(7, 8); 1 }
    our sub m9 { @a.splice(0, 1, 9); 1 }
    our sub m10 { push @a, 4; 1 }
    our sub m11 { @a = @a.reverse; 1 }
    our sub m12 { @a.=sort(-*); 1 }
    our sub m13 { @a[0, 1] = 8, 9; 1 }
    our sub m14 { @a[0] := 5; 1 }
    our sub m15 { @a[2][1] = 5; 1 }
    our sub m16 { @a[3] //= 5; 1 }
    our sub m17 { @a[2;1] = 6; 1 }
    our sub m18 { for ^300 { @a[0] = $_ }; 1 }
    our sub m19 { for ^300 { @a[0] += 2; @a[1]-- }; 1 }
    our sub m20 { my $i = 0; while $i < 300 { @a[$i % 2] = $i; $i++ }; 1 }
    our sub m21 { for ^20 { @a.push($_) }; @a.pop for ^10; 1 }
    our sub m22 { start { @a[1] = 9; @a.push(5) }.result; 1 }
    our sub m23 { (1, 2).map({ @a[$_ - 1] = $_; @a.push(6) }).eager; 1 }
    our sub m24 { %h<a> = 3; 1 }
    our sub m25 { %h<b>++; 1 }
    our sub m26 { %h<a>:delete; 1 }
    our sub m27 { %h.push((c => 4)); 1 }
    our sub m28 { %h<x><y> = 4; 1 }
    our sub m29 { %h = q => 1; 1 }
    our sub m30 { %h<a b> = 7, 8; 1 }
    our sub m31 { %h<k>.push(7); 1 }
    our sub m32 { %h<n> //= 3; %h<p> := 4; 1 }
    our sub m33 { for ^300 { %h{$_ % 3}++; %h<a> = $_ }; 1 }
    our sub m34 { start { %h<s> = 9 }.result; 1 }
    our sub m35 { %h<x>.push(1); %h<x>.pop; %h{1;2} = 3; 1 }
    our sub subs() { &m0, &m1, &m2, &m3, &m4, &m5, &m6, &m7, &m8, &m9, &m10, &m11, &m12, &m13, &m14, &m15, &m16, &m17, &m18, &m19, &m20, &m21, &m22, &m23, &m24, &m25, &m26, &m27, &m28, &m29, &m30, &m31, &m32, &m33, &m34, &m35 }
}

module InOur {
    our @a = 30, 40;
    our %h = a => 1;
    our sub shown() { @a.raku ~ %h.sort.map({ .key ~ .value.raku }).join(" ") }
    our sub reset() { @a = 30, 40; %h = a => 1 }
    our sub typed() { my Int @a = 1, 2; my Int %h = a => 1; 1 }
    our sub m0 { @a.push(4); 1 }
    our sub m1 { @a[0] = 3; 1 }
    our sub m2 { @a[0]++; 1 }
    our sub m3 { @a[1] += 3; 1 }
    our sub m4 { @a.pop; 1 }
    our sub m5 { @a.shift; 1 }
    our sub m6 { @a.unshift(7); 1 }
    our sub m7 { @a.append(7, 8); 1 }
    our sub m8 { @a.prepend(7, 8); 1 }
    our sub m9 { @a.splice(0, 1, 9); 1 }
    our sub m10 { push @a, 4; 1 }
    our sub m11 { @a = @a.reverse; 1 }
    our sub m12 { @a.=sort(-*); 1 }
    our sub m13 { @a[0, 1] = 8, 9; 1 }
    our sub m14 { @a[0] := 5; 1 }
    our sub m15 { @a[2][1] = 5; 1 }
    our sub m16 { @a[3] //= 5; 1 }
    our sub m17 { @a[2;1] = 6; 1 }
    our sub m18 { for ^300 { @a[0] = $_ }; 1 }
    our sub m19 { for ^300 { @a[0] += 2; @a[1]-- }; 1 }
    our sub m20 { my $i = 0; while $i < 300 { @a[$i % 2] = $i; $i++ }; 1 }
    our sub m21 { for ^20 { @a.push($_) }; @a.pop for ^10; 1 }
    our sub m22 { start { @a[1] = 9; @a.push(5) }.result; 1 }
    our sub m23 { (1, 2).map({ @a[$_ - 1] = $_; @a.push(6) }).eager; 1 }
    our sub m24 { %h<a> = 3; 1 }
    our sub m25 { %h<b>++; 1 }
    our sub m26 { %h<a>:delete; 1 }
    our sub m27 { %h.push((c => 4)); 1 }
    our sub m28 { %h<x><y> = 4; 1 }
    our sub m29 { %h = q => 1; 1 }
    our sub m30 { %h<a b> = 7, 8; 1 }
    our sub m31 { %h<k>.push(7); 1 }
    our sub m32 { %h<n> //= 3; %h<p> := 4; 1 }
    our sub m33 { for ^300 { %h{$_ % 3}++; %h<a> = $_ }; 1 }
    our sub m34 { start { %h<s> = 9 }.result; 1 }
    our sub m35 { %h<x>.push(1); %h<x>.pop; %h{1;2} = 3; 1 }
    our sub subs() { &m0, &m1, &m2, &m3, &m4, &m5, &m6, &m7, &m8, &m9, &m10, &m11, &m12, &m13, &m14, &m15, &m16, &m17, &m18, &m19, &m20, &m21, &m22, &m23, &m24, &m25, &m26, &m27, &m28, &m29, &m30, &m31, &m32, &m33, &m34, &m35 }
}
