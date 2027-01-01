use Test;

# A method that rebinds an array or a hash of its package rebinds it for the other routines of the package too.

plan 30;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my class K0 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := [7]; out @z; @z }; method g { @z } }; K0.h; out K0.g; K0.h; out K0.g;
    is @out.join('~'), '[7]~[7]~[7]~[7]', 'my class K0 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    my class K1 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := [7]; out @z; @z }; method g { {; @z }() } }; K1.h; out K1.g; K1.h; out K1.g;
    is @out.join('~'), '[7]~[7]~[7]~[7]', 'my class K1 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    my class K2 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := @q; out @z; @z }; our sub g($?) { @z } }; K2.h; out K2::g(); K2.h; out K2::g();
    is @out.join('~'), '[7]~[7]~[7]~[7]', 'my class K2 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    my class K3 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := (7,8); out @z; @z }; method g { (sub { @z })() } }; K3.h; out K3.g; K3.h; out K3.g;
    is @out.join('~'), '(7 8)~(7 8)~(7 8)~(7 8)', 'my class K3 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    my class K4 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := @$w; out @z; @z }; method g { @z = 5=>6; @z } }; K4.h; out K4.g; K4.h; out K4.g;
    is @out.join('~'), '[3]~[5 => 6]~[3]~[5 => 6]', 'my class K4 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    my class K5 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := self.mk; out @z; @z }; method g { @z.elems } }; K5.h; out K5.g; K5.h; out K5.g;
    is @out.join('~'), '[9]~1~[9]~1', 'my class K5 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    my class K6 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := {b=>7}; out %z; %z }; method g { %z } }; K6.h; out K6.g; K6.h; out K6.g;
    is @out.join('~'), '{b => 7}~{b => 7}~{b => 7}~{b => 7}', 'my class K6 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    my class K7 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := {b=>7}; out %z; %z }; method g { {; %z }() } }; K7.h; out K7.g; K7.h; out K7.g;
    is @out.join('~'), '{b => 7}~{b => 7}~{b => 7}~{b => 7}', 'my class K7 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    my class K8 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := %q; out %z; %z }; our sub g($?) { %z } }; K8.h; out K8::g(); K8.h; out K8::g();
    is @out.join('~'), '{b => 7}~{b => 7}~{b => 7}~{b => 7}', 'my class K8 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    my class K9 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := %$y; out %z; %z }; method g { (sub { %z })() } }; K9.h; out K9.g; K9.h; out K9.g;
    is @out.join('~'), '{d => 1}~{d => 1}~{d => 1}~{d => 1}', 'my class K9 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    my class K10 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := self.mh; out %z; %z }; method g { %z = 5=>6; %z } }; K10.h; out K10.g; K10.h; out K10.g;
    is @out.join('~'), '{c => 9}~{5 => 6}~{c => 9}~{5 => 6}', 'my class K10 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %';
}

{
    @out = ();
    grammar G11 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := [7]; out @z; @z }; method g { @z.elems } }; G11.h; out G11.g; G11.h; out G11.g;
    is @out.join('~'), '[7]~1~[7]~1', 'grammar G11 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    grammar G12 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := @q; out @z; @z }; method g { @z } }; G12.h; out G12.g; G12.h; out G12.g;
    is @out.join('~'), '[7]~[7]~[7]~[7]', 'grammar G12 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    grammar G13 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := @q; out @z; @z }; method g { {; @z }() } }; G13.h; out G13.g; G13.h; out G13.g;
    is @out.join('~'), '[7]~[7]~[7]~[7]', 'grammar G13 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    grammar G14 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := (7,8); out @z; @z }; our sub g($?) { @z } }; G14.h; out G14::g(); G14.h; out G14::g();
    is @out.join('~'), '(7 8)~(7 8)~(7 8)~(7 8)', 'grammar G14 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    grammar G15 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := @$w; out @z; @z }; method g { (sub { @z })() } }; G15.h; out G15.g; G15.h; out G15.g;
    is @out.join('~'), '[3]~[3]~[3]~[3]', 'grammar G15 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    grammar G16 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; @z := self.mk; out @z; @z }; method g { @z = 5=>6; @z } }; G16.h; out G16.g; G16.h; out G16.g;
    is @out.join('~'), '[9]~[5 => 6]~[9]~[5 => 6]', 'grammar G16 { our @z = (1,2); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q ';
}

{
    @out = ();
    grammar G17 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := {b=>7}; out %z; %z }; method g { %z.elems } }; G17.h; out G17.g; G17.h; out G17.g;
    is @out.join('~'), '{b => 7}~1~{b => 7}~1', 'grammar G17 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    grammar G18 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := %q; out %z; %z }; method g { %z } }; G18.h; out G18.g; G18.h; out G18.g;
    is @out.join('~'), '{b => 7}~{b => 7}~{b => 7}~{b => 7}', 'grammar G18 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    grammar G19 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := %q; out %z; %z }; method g { {; %z }() } }; G19.h; out G19.g; G19.h; out G19.g;
    is @out.join('~'), '{b => 7}~{b => 7}~{b => 7}~{b => 7}', 'grammar G19 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    grammar G20 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := %$y; out %z; %z }; our sub g($?) { %z } }; G20.h; out G20::g(); G20.h; out G20::g();
    is @out.join('~'), '{d => 1}~{d => 1}~{d => 1}~{d => 1}', 'grammar G20 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    grammar G21 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q = b=>7; my $w = [3]; my $y = {d=>1}; %z := self.mh; out %z; %z }; method g { (sub { %z })() } }; G21.h; out G21.g; G21.h; out G21.g;
    is @out.join('~'), '{c => 9}~{c => 9}~{c => 9}~{c => 9}', 'grammar G21 { our %z = (a=>1); method mk { [9] }; method mh { %(c=>9) }; method h { my @q = 7; my %q';
}

{
    @out = ();
    my class K22 { our $z = 1; my $c = { $z }; method h { $z := 7; 1 }; method g { $c() } }; out K22.h; out K22.g;
    is @out.join('~'), '1~7', 'my class K22 { our $z = 1; my $c = { $z }; method h { $z := 7; 1 }; method g { $c() } }; say K22.h; ';
}

{
    @out = ();
    my class K23 { our $z = 1; method h { sub f { $z := 7 }; f; 1 }; method g { $z } }; out K23.h; out K23.g;
    is @out.join('~'), '1~7', 'my class K23 { our $z = 1; method h { sub f { $z := 7 }; f; 1 }; method g { $z } }; say K23.h; say K';
}

{
    @out = ();
    my class K24 { our $z = 1; method h { { $z := 7 }(); 1 }; method g { $z } }; out K24.h; out K24.g;
    is @out.join('~'), '1~7', 'my class K24 { our $z = 1; method h { { $z := 7 }(); 1 }; method g { $z } }; say K24.h; say K24.g';
}

{
    @out = ();
    my class K25 { our $z = 1; method h { my $q = 7; { $z := $q }(); 1 }; method g { $z } }; out K25.h; out K25.g;
    is @out.join('~'), '1~7', 'my class K25 { our $z = 1; method h { my $q = 7; { $z := $q }(); 1 }; method g { $z } }; say K25.h; ';
}

{
    @out = ();
    my class K26 { our @z = 1,2; method h { my @q = 7; { @z := @q }(); 1 }; method g { @z } }; out K26.h; out K26.g;
    is @out.join('~'), '1~[7]', 'my class K26 { our @z = 1,2; method h { my @q = 7; { @z := @q }(); 1 }; method g { @z } }; say K26.h';
}

{
    @out = ();
    my class K27 { our @z = 1,2; my sub f { @z := [7] }; method h { f; 1 }; method g { @z } }; out K27.h; out K27.g;
    is @out.join('~'), '1~[7]', 'my class K27 { our @z = 1,2; my sub f { @z := [7] }; method h { f; 1 }; method g { @z } }; say K27.h';
}

{
    @out = ();
    my class K28 { our @z = 1,2; our sub f { @z := [7] }; method h { f; 1 }; method g { @z } }; out K28.h; out K28.g;
    is @out.join('~'), '1~[7]', 'my class K28 { our @z = 1,2; our sub f { @z := [7] }; method h { f; 1 }; method g { @z } }; say K28.';
}

{
    @out = ();
    my class K29 { our %z = a=>1; my sub f { my %q = b=>1; %z := %q }; method h { f; 1 }; method g { %z } }; out K29.h; out K29.g;
    is @out.join('~'), '1~{b => 1}', 'my class K29 { our %z = a=>1; my sub f { my %q = b=>1; %z := %q }; method h { f; 1 }; method g { %z ';
}
