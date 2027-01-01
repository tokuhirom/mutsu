# Writes of a module's own containers, every one named as a variable of the
# program that calls them. Loaded by
# t/modules/module-containers-under-a-caller-variable.t.
unit module ClashPackage;
our %h;
our @a = 1, 2, 3;
our $s = {};

sub hst is export { %h<a> = 1; %h<a>.raku }
sub hst-b is export { { %h<a> = 1 }(); %h<a>.raku }
sub hst-n is export { my sub inner { %h<a> = 1 }; inner(); %h<a>.raku }
sub hinc is export { %h<b>++; %h<b>.raku }
sub hinc-b is export { { %h<b>++ }(); %h<b>.raku }
sub hinc-n is export { my sub inner { %h<b>++ }; inner(); %h<b>.raku }
sub had is export { %h<c> += 2; %h<c>.raku }
sub had-b is export { { %h<c> += 2 }(); %h<c>.raku }
sub had-n is export { my sub inner { %h<c> += 2 }; inner(); %h<c>.raku }
sub hnst is export { %h<d><e> = 3; %h<d>.raku }
sub hnst-b is export { { %h<d><e> = 3 }(); %h<d>.raku }
sub hnst-n is export { my sub inner { %h<d><e> = 3 }; inner(); %h<d>.raku }
sub hdeep is export { %h<x><y><z> = 1; %h<x>.raku }
sub hdeep-b is export { { %h<x><y><z> = 1 }(); %h<x>.raku }
sub hdeep-n is export { my sub inner { %h<x><y><z> = 1 }; inner(); %h<x>.raku }
sub hpos is export { %h<l>[1] = 4; %h<l>.raku }
sub hpos-b is export { { %h<l>[1] = 4 }(); %h<l>.raku }
sub hpos-n is export { my sub inner { %h<l>[1] = 4 }; inner(); %h<l>.raku }
sub hsl is export { %h<f g> = 5, 6; (%h<f g>).raku }
sub hsl-b is export { { %h<f g> = 5, 6 }(); (%h<f g>).raku }
sub hsl-n is export { my sub inner { %h<f g> = 5, 6 }; inner(); (%h<f g>).raku }
sub hor is export { %h<o> //= 7; %h<o>.raku }
sub hor-b is export { { %h<o> //= 7 }(); %h<o>.raku }
sub hor-n is export { my sub inner { %h<o> //= 7 }; inner(); %h<o>.raku }
sub hpu is export { %h<p>.push(9); %h<p>.raku }
sub hpu-b is export { { %h<p>.push(9) }(); %h<p>.raku }
sub hpu-n is export { my sub inner { %h<p>.push(9) }; inner(); %h<p>.raku }
sub hmul is export { %h{'j'; 'k'} = 1; %h<j>.raku }
sub hmul-b is export { { %h{'j'; 'k'} = 1 }(); %h<j>.raku }
sub hmul-n is export { my sub inner { %h{'j'; 'k'} = 1 }; inner(); %h<j>.raku }
sub hmuln is export { %h<d>{'j'; 'k'} = 1; %h<d>.raku }
sub hmuln-b is export { { %h<d>{'j'; 'k'} = 1 }(); %h<d>.raku }
sub hmuln-n is export { my sub inner { %h<d>{'j'; 'k'} = 1 }; inner(); %h<d>.raku }
sub hdel is export { %h<a>:delete; (%h<a>:exists).raku }
sub hdel-b is export { { %h<a>:delete }(); (%h<a>:exists).raku }
sub hdel-n is export { my sub inner { %h<a>:delete }; inner(); (%h<a>:exists).raku }
sub has is export { %h = m => 1, n => 2; %h.raku }
sub has-b is export { { %h = m => 1, n => 2 }(); %h.raku }
sub has-n is export { my sub inner { %h = m => 1, n => 2 }; inner(); %h.raku }
sub ast is export { @a[0] = 7; @a.raku }
sub ast-b is export { { @a[0] = 7 }(); @a.raku }
sub ast-n is export { my sub inner { @a[0] = 7 }; inner(); @a.raku }
sub ainc is export { @a[1]++; @a.raku }
sub ainc-b is export { { @a[1]++ }(); @a.raku }
sub ainc-n is export { my sub inner { @a[1]++ }; inner(); @a.raku }
sub anst is export { @a[3]<e> = 3; @a.raku }
sub anst-b is export { { @a[3]<e> = 3 }(); @a.raku }
sub anst-n is export { my sub inner { @a[3]<e> = 3 }; inner(); @a.raku }
sub adeep is export { @a[4][1][1] = 1; @a.raku }
sub adeep-b is export { { @a[4][1][1] = 1 }(); @a.raku }
sub adeep-n is export { my sub inner { @a[4][1][1] = 1 }; inner(); @a.raku }
sub amul is export { @a[5; 1] = 3; @a.raku }
sub amul-b is export { { @a[5; 1] = 3 }(); @a.raku }
sub amul-n is export { my sub inner { @a[5; 1] = 3 }; inner(); @a.raku }
sub asl is export { @a[0, 1] = 5, 6; @a.raku }
sub asl-b is export { { @a[0, 1] = 5, 6 }(); @a.raku }
sub asl-n is export { my sub inner { @a[0, 1] = 5, 6 }; inner(); @a.raku }
sub apu is export { @a.push(9); @a.raku }
sub apu-b is export { { @a.push(9) }(); @a.raku }
sub apu-n is export { my sub inner { @a.push(9) }; inner(); @a.raku }
sub arev is export { @a .= reverse; @a.raku }
sub arev-b is export { { @a .= reverse }(); @a.raku }
sub arev-n is export { my sub inner { @a .= reverse }; inner(); @a.raku }
sub aas is export { @a = 1, 2, 3; @a.raku }
sub aas-b is export { { @a = 1, 2, 3 }(); @a.raku }
sub aas-n is export { my sub inner { @a = 1, 2, 3 }; inner(); @a.raku }
sub sst is export { $s<a> = 1; $s<a>.raku }
sub sst-b is export { { $s<a> = 1 }(); $s<a>.raku }
sub sst-n is export { my sub inner { $s<a> = 1 }; inner(); $s<a>.raku }
sub sinc is export { $s<b>++; $s<b>.raku }
sub sinc-b is export { { $s<b>++ }(); $s<b>.raku }
sub sinc-n is export { my sub inner { $s<b>++ }; inner(); $s<b>.raku }
sub snst is export { $s<d><e> = 3; $s<d>.raku }
sub snst-b is export { { $s<d><e> = 3 }(); $s<d>.raku }
sub snst-n is export { my sub inner { $s<d><e> = 3 }; inner(); $s<d>.raku }
sub sdeep is export { $s<x><y><z> = 1; $s<x>.raku }
sub sdeep-b is export { { $s<x><y><z> = 1 }(); $s<x>.raku }
sub sdeep-n is export { my sub inner { $s<x><y><z> = 1 }; inner(); $s<x>.raku }
sub spu is export { $s<p>.push(9); $s<p>.raku }
sub spu-b is export { { $s<p>.push(9) }(); $s<p>.raku }
sub spu-n is export { my sub inner { $s<p>.push(9) }; inner(); $s<p>.raku }
sub smul is export { $s{'j'; 'k'} = 1; $s<j>.raku }
sub smul-b is export { { $s{'j'; 'k'} = 1 }(); $s<j>.raku }
sub smul-n is export { my sub inner { $s{'j'; 'k'} = 1 }; inner(); $s<j>.raku }
sub sdel is export { $s<a>:delete; ($s<a>:exists).raku }
sub sdel-b is export { { $s<a>:delete }(); ($s<a>:exists).raku }
sub sdel-n is export { my sub inner { $s<a>:delete }; inner(); ($s<a>:exists).raku }
sub sdinc is export { $s<d><e>++; $s<d>.raku }
sub sdinc-b is export { { $s<d><e>++ }(); $s<d>.raku }
sub sdinc-n is export { my sub inner { $s<d><e>++ }; inner(); $s<d>.raku }
sub sbi is export { $s<i> := 8; $s<i>.raku }
sub sbi-b is export { { $s<i> := 8 }(); $s<i>.raku }
sub sbi-n is export { my sub inner { $s<i> := 8 }; inner(); $s<i>.raku }
sub sdd is export { $s<d><e>:delete; $s<d>.raku }
sub sdd-b is export { { $s<d><e>:delete }(); $s<d>.raku }
sub sdd-n is export { my sub inner { $s<d><e>:delete }; inner(); $s<d>.raku }

class ClashClass is export {
    my %h;
    my @a = 1, 2, 3;
    my $s = {};
    method hst { %h<a> = 1; %h<a>.raku }
    method hst-b { { %h<a> = 1 }(); %h<a>.raku }
    method hst-n { my sub inner { %h<a> = 1 }; inner(); %h<a>.raku }
    method hinc { %h<b>++; %h<b>.raku }
    method hinc-b { { %h<b>++ }(); %h<b>.raku }
    method hinc-n { my sub inner { %h<b>++ }; inner(); %h<b>.raku }
    method had { %h<c> += 2; %h<c>.raku }
    method had-b { { %h<c> += 2 }(); %h<c>.raku }
    method had-n { my sub inner { %h<c> += 2 }; inner(); %h<c>.raku }
    method hnst { %h<d><e> = 3; %h<d>.raku }
    method hnst-b { { %h<d><e> = 3 }(); %h<d>.raku }
    method hnst-n { my sub inner { %h<d><e> = 3 }; inner(); %h<d>.raku }
    method hdeep { %h<x><y><z> = 1; %h<x>.raku }
    method hdeep-b { { %h<x><y><z> = 1 }(); %h<x>.raku }
    method hdeep-n { my sub inner { %h<x><y><z> = 1 }; inner(); %h<x>.raku }
    method hpos { %h<l>[1] = 4; %h<l>.raku }
    method hpos-b { { %h<l>[1] = 4 }(); %h<l>.raku }
    method hpos-n { my sub inner { %h<l>[1] = 4 }; inner(); %h<l>.raku }
    method hsl { %h<f g> = 5, 6; (%h<f g>).raku }
    method hsl-b { { %h<f g> = 5, 6 }(); (%h<f g>).raku }
    method hsl-n { my sub inner { %h<f g> = 5, 6 }; inner(); (%h<f g>).raku }
    method hor { %h<o> //= 7; %h<o>.raku }
    method hor-b { { %h<o> //= 7 }(); %h<o>.raku }
    method hor-n { my sub inner { %h<o> //= 7 }; inner(); %h<o>.raku }
    method hpu { %h<p>.push(9); %h<p>.raku }
    method hpu-b { { %h<p>.push(9) }(); %h<p>.raku }
    method hpu-n { my sub inner { %h<p>.push(9) }; inner(); %h<p>.raku }
    method hmul { %h{'j'; 'k'} = 1; %h<j>.raku }
    method hmul-b { { %h{'j'; 'k'} = 1 }(); %h<j>.raku }
    method hmul-n { my sub inner { %h{'j'; 'k'} = 1 }; inner(); %h<j>.raku }
    method hmuln { %h<d>{'j'; 'k'} = 1; %h<d>.raku }
    method hmuln-b { { %h<d>{'j'; 'k'} = 1 }(); %h<d>.raku }
    method hmuln-n { my sub inner { %h<d>{'j'; 'k'} = 1 }; inner(); %h<d>.raku }
    method hdel { %h<a>:delete; (%h<a>:exists).raku }
    method hdel-b { { %h<a>:delete }(); (%h<a>:exists).raku }
    method hdel-n { my sub inner { %h<a>:delete }; inner(); (%h<a>:exists).raku }
    method has { %h = m => 1, n => 2; %h.raku }
    method has-b { { %h = m => 1, n => 2 }(); %h.raku }
    method has-n { my sub inner { %h = m => 1, n => 2 }; inner(); %h.raku }
    method ast { @a[0] = 7; @a.raku }
    method ast-b { { @a[0] = 7 }(); @a.raku }
    method ast-n { my sub inner { @a[0] = 7 }; inner(); @a.raku }
    method ainc { @a[1]++; @a.raku }
    method ainc-b { { @a[1]++ }(); @a.raku }
    method ainc-n { my sub inner { @a[1]++ }; inner(); @a.raku }
    method anst { @a[3]<e> = 3; @a.raku }
    method anst-b { { @a[3]<e> = 3 }(); @a.raku }
    method anst-n { my sub inner { @a[3]<e> = 3 }; inner(); @a.raku }
    method adeep { @a[4][1][1] = 1; @a.raku }
    method adeep-b { { @a[4][1][1] = 1 }(); @a.raku }
    method adeep-n { my sub inner { @a[4][1][1] = 1 }; inner(); @a.raku }
    method amul { @a[5; 1] = 3; @a.raku }
    method amul-b { { @a[5; 1] = 3 }(); @a.raku }
    method amul-n { my sub inner { @a[5; 1] = 3 }; inner(); @a.raku }
    method asl { @a[0, 1] = 5, 6; @a.raku }
    method asl-b { { @a[0, 1] = 5, 6 }(); @a.raku }
    method asl-n { my sub inner { @a[0, 1] = 5, 6 }; inner(); @a.raku }
    method apu { @a.push(9); @a.raku }
    method apu-b { { @a.push(9) }(); @a.raku }
    method apu-n { my sub inner { @a.push(9) }; inner(); @a.raku }
    method arev { @a .= reverse; @a.raku }
    method arev-b { { @a .= reverse }(); @a.raku }
    method arev-n { my sub inner { @a .= reverse }; inner(); @a.raku }
    method aas { @a = 1, 2, 3; @a.raku }
    method aas-b { { @a = 1, 2, 3 }(); @a.raku }
    method aas-n { my sub inner { @a = 1, 2, 3 }; inner(); @a.raku }
    method sst { $s<a> = 1; $s<a>.raku }
    method sst-b { { $s<a> = 1 }(); $s<a>.raku }
    method sst-n { my sub inner { $s<a> = 1 }; inner(); $s<a>.raku }
    method sinc { $s<b>++; $s<b>.raku }
    method sinc-b { { $s<b>++ }(); $s<b>.raku }
    method sinc-n { my sub inner { $s<b>++ }; inner(); $s<b>.raku }
    method snst { $s<d><e> = 3; $s<d>.raku }
    method snst-b { { $s<d><e> = 3 }(); $s<d>.raku }
    method snst-n { my sub inner { $s<d><e> = 3 }; inner(); $s<d>.raku }
    method sdeep { $s<x><y><z> = 1; $s<x>.raku }
    method sdeep-b { { $s<x><y><z> = 1 }(); $s<x>.raku }
    method sdeep-n { my sub inner { $s<x><y><z> = 1 }; inner(); $s<x>.raku }
    method spu { $s<p>.push(9); $s<p>.raku }
    method spu-b { { $s<p>.push(9) }(); $s<p>.raku }
    method spu-n { my sub inner { $s<p>.push(9) }; inner(); $s<p>.raku }
    method smul { $s{'j'; 'k'} = 1; $s<j>.raku }
    method smul-b { { $s{'j'; 'k'} = 1 }(); $s<j>.raku }
    method smul-n { my sub inner { $s{'j'; 'k'} = 1 }; inner(); $s<j>.raku }
    method sdel { $s<a>:delete; ($s<a>:exists).raku }
    method sdel-b { { $s<a>:delete }(); ($s<a>:exists).raku }
    method sdel-n { my sub inner { $s<a>:delete }; inner(); ($s<a>:exists).raku }
    method sdinc { $s<d><e>++; $s<d>.raku }
    method sdinc-b { { $s<d><e>++ }(); $s<d>.raku }
    method sdinc-n { my sub inner { $s<d><e>++ }; inner(); $s<d>.raku }
    method sbi { $s<i> := 8; $s<i>.raku }
    method sbi-b { { $s<i> := 8 }(); $s<i>.raku }
    method sbi-n { my sub inner { $s<i> := 8 }; inner(); $s<i>.raku }
    method sdd { $s<d><e>:delete; $s<d>.raku }
    method sdd-b { { $s<d><e>:delete }(); $s<d>.raku }
    method sdd-n { my sub inner { $s<d><e>:delete }; inner(); $s<d>.raku }
}
