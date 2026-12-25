use Test;

# A chained store that applies a positional subscript to a value that is one
# item, or closes with `*`; `++` on a slice (#24163).

plan 108;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @a = {},; @a[0][0] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = {a=>1},; @a[0][*] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = {a=>1},; @a[0][1] = 5; @a })).raku,
    Q｢"X::OutOfRange"｣;
is (e({ my @a = {a=>1,b=>2},; @a[0][*] = 5; @a })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @a = {a=>1},; @a[0][0,] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = 3,; @a[0][*] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = [1,2],; @a[0][*] = 5,6; @a })).raku,
    Q｢$[[5, 6],]｣;
is (e({ my %h; %h<x>[*] = 5; %h })).raku,
    Q｢${:x($[5])}｣;
is (e({ my @a = 1,2; @a[*]++; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my $x = 5; $x[0,1]++; $x })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my $h = {}; $h[*]++; $h })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = 3,; @a[0][0] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = 3,; @a[0][1] = 5; @a })).raku,
    Q｢"X::OutOfRange"｣;
is (e({ my %h = x => 3; %h<x>[0] = 5; %h })).raku,
    Q｢${:x(5)}｣;
is (e({ my %h = x => {a=>1}; %h<x>[0] = 5; %h })).raku,
    Q｢${:x(5)}｣;
is (e({ my %h = x => {a=>1}; %h<x>[*-1] = 5; %h })).raku,
    Q｢${:x(5)}｣;
is (e({ my %h = x => {a=>1}; %h<x>[1] = 5; %h })).raku,
    Q｢"X::OutOfRange"｣;
is (e({ my %h = x => {a=>1}; %h<x>[0,1] = 5,6; %h })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @a = {a=>1},; @a[0][0]++; @a })).raku,
    Q｢"X::Method::NotFound"｣;
is (e({ my @a = 3,; @a[0][0]++; @a })).raku,
    Q｢$[4]｣;
is (e({ my @a = 3,; @a[0][0] += 4; @a })).raku,
    Q｢$[7]｣;
is (e({ my @a = {a=>1},; @a[0][0] += 4; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = "ab",; @a[0][0] = "c"; @a })).raku,
    Q｢$["c"]｣;
is (e({ my @a = [[3,4],],; @a[0][0][*] = 7,8; @a })).raku,
    Q｢$[[[7, 8],],]｣;
is (e({ my @a = [{b=>1},],; @a[0][0][0] = 7; @a })).raku,
    Q｢$[[7],]｣;
is (e({ my %h = x => {y => {z=>1}}; %h<x><y>[0] = 7; %h })).raku,
    Q｢${:x(${:y(7)})}｣;
is (e({ my %h = x => {y => {z=>1}}; %h<x><y>[*] = 7; %h })).raku,
    Q｢${:x(${:y(7)})}｣;
is (e({ my @a = [1,2],; @a[0][*]++; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = {a=>1},; @a[0][*]++; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = 1,2; @a[*] += 3; @a })).raku,
    Q｢$[5, Any]｣;
is (e({ my @a = 1,2; ++@a[*]; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = 1,2; @a[*]--; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = 1,2; @a[0,1]++; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my %h = a=>1; %h{*}++; %h })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my %h = a=>1,b=>2; %h<a b>++; %h })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my %h = a=>[1,2]; %h<a>[*] = 7,8; %h })).raku,
    Q｢${:a($[7, 8])}｣;
is (e({ my @a = %(a=>[1,2]),; @a[0]<a>[*] = 7,8; @a })).raku,
    Q｢$[{:a($[7, 8])},]｣;
is (e({ my @a; @a[0][*] = 5,6; @a })).raku,
    Q｢$[[5],]｣;
is (e({ my @a; @a[1][*] = 5; @a })).raku,
    Q｢$[Any, [5]]｣;
is (e({ my %h; %h<x><y>[*] = 5,6; %h })).raku,
    Q｢${:x(${:y($[5])})}｣;
is (e({ my $x = {a=>1}; $x<a>[0] = 9; $x })).raku,
    Q｢${:a(9)}｣;
is (e({ my $x = {a=>1}; $x<a>[*] = 9; $x })).raku,
    Q｢${:a(9)}｣;
is (e({ my $x = [{a=>1},]; $x[0][0] = 9; $x })).raku,
    Q｢$[9]｣;
is (e({ my $x = [{a=>1},]; $x[0][*] = 9; $x })).raku,
    Q｢$[9]｣;
is (e({ my $x = [[1,2],]; $x[0][*] = 9,8; $x })).raku,
    Q｢$[[9, 8],]｣;
is (e({ my @a = {a=>1},; (@a[0][0]) = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = {a=>1},; my $r = (@a[0][0] = 5); $r })).raku,
    Q｢5｣;
is (e({ my @a = [1,2],; my $r = (@a[0][*] = 5,6); $r })).raku,
    Q｢$(5, 6)｣;
is (e({ my %h{Int}; %h{1}[*] = 5,6; %h })).raku,
    Q｢$(my Any %{Int} = 1 => $[5])｣;
is (e({ my @a = Any,; @a[0][*] = 5,6; @a })).raku,
    Q｢$[[5],]｣;
is (e({ class A51 { has $.v is rw = {a=>1} }; my $o = A51.new; $o.v[0] = 5; $o.v })).raku,
    Q｢5｣;
is (e({ class A52 { has $.v is rw = {a=>1} }; my $o = A52.new; $o.v[*] = 5; $o.v })).raku,
    Q｢5｣;
is (e({ class A53 { has @.v = {a=>1}, }; my $o = A53.new; $o.v[0][0] = 5; $o.v })).raku,
    Q｢$[5]｣;
is (e({ class A54 { has @.v = [1,2], ; method m { @!v[0][*] = 5,6; @!v } }; A54.new.m })).raku,
    Q｢$[[5, 6],]｣;
is (e({ class A55 { has %.v = x=>{a=>1} ; method m { %!v<x>[0] = 5; %!v } }; A55.new.m })).raku,
    Q｢${:x(5)}｣;
is (e({ my @a = (1=>2),; @a[0][0] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = set(1),; @a[0][0] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = (1,2),; @a[0][0] = 5; @a })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @a = (1,2),; @a[0][*] = 5,6; @a })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my Int @a = 3,; @a[0][0] = "x"; @a })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @a = {a=>1},; @a[0][*-1] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = {a=>1},; @a[0][0] := 5; @a })).raku,
    Q｢"X::Bind"｣;
is (e({ my @a = {a=>1},; my $b := @a[0]; $b[0] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = {a=>1},; for @a { $_[0] = 5 }; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = {a=>1},; @a[0][0]<x> = 5; @a })).raku,
    Q｢$[{:a(1), :x(5)},]｣;
is (e({ my @a = [1,2],[3,4]; @a[*][0] = 5; @a })).raku,
    Q｢$[5, [3, 4]]｣;
is (e({ my $n; $n[0][*] = 5; $n })).raku,
    Q｢$[[5],]｣;
is (e({ my $n; $n<a>[*] = 5; $n })).raku,
    Q｢${:a($[5])}｣;
is (e({ my $h = {}; $h[*] = 5; $h })).raku,
    Q｢${}｣;
is (e({ my $h = {a=>1,b=>2}; $h[*] = 5; $h })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my $h = {a=>1,b=>2}; $h[*] = 5,6; $h })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my %h = a=>1,b=>2; %h[*] = 5,6; %h })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my %h; %h[*] = 5,6; %h })).raku,
    Q｢${}｣;
is (e({ my $l = (1,2); $l[*] = 5,6; $l })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my $l = (1,2); $l[0,1] = 5,6; $l })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @a = {},; @a[0][*] = 5; @a })).raku,
    Q｢$[{},]｣;
is (e({ my @a = (1,2),; @a[0][0,1] = 5,6; @a })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my ($x,$y) = 1,2; my @a = $($x,$y),; @a[0][*] = 5,6; ($x,$y) })).raku,
    Q｢$(5, 6)｣;
is (e({ my @a = (),; @a[0][*] = 5,6; @a })).raku,
    Q｢$[(),]｣;
is (e({ my @a = set(1,2),; @a[0][*] = 5,6; @a })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my $s = set(1,2); $s[*] = 5; $s })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my $n; $n[*] = 5; $n })).raku,
    Q｢$[5]｣;
is (e({ my @a = [],; @a[0][*] = 5; @a })).raku,
    Q｢$[[],]｣;
is (e({ my $x = {a=>1}; $x[0][0] = 5; $x })).raku,
    Q｢5｣;
is (e({ my %x = a=>1; %x[0][0] = (b=>2); %x })).raku,
    Q｢${:b(2)}｣;
is (e({ my $x = 3; $x[0][0][0] = 5; $x })).raku,
    Q｢5｣;
is (e({ my $x = 3; $x[0][*] = 5,6; $x })).raku,
    Q｢5｣;
is (e({ my @a = {a=>1},; @a[*-1][0] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my %h{Int} = 1=>{a=>1}; %h{1}[0] = 5; %h })).raku,
    Q｢$(my Any %{Int} = 1 => 5)｣;
is (e({ my %h{Int} = 1=>[1,2]; %h{1}[*] = 5,6; %h })).raku,
    Q｢$(my Any %{Int} = 1 => $[5, 6])｣;
is (e({ my $i = 0; my @a = {a=>1},; @a[$i][$i] = 5; @a })).raku,
    Q｢$[5]｣;
is (e({ my @a = [1,2],; @a[0][0..*] = 5,6; @a })).raku,
    Q｢$[[5, 6],]｣;
is (e({ my @a = [1,2],; @a[0][0..1] = 5,6; @a })).raku,
    Q｢$[[5, 6],]｣;
is (e({ my @a = {a=>1},{b=>1}; @a[0,1][0] = 5; @a })).raku,
    Q｢$[5, {:b(1)}]｣;
is (e({ my @a = {a=>{b=>1}},; @a[0]<a>[0]<c> = 5; @a })).raku,
    Q｢$[{:a(${:b(1), :c(5)})},]｣;
is (e({ my @a = {a=>{b=>1}},; @a[0][0]<a>[0]<c> = 5; @a })).raku,
    Q｢$[{:a(${:b(1), :c(5)})},]｣;
is (e({ my Int @a = 3,; @a[0][0] = "x"; @a })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my Int %h = a=>3; %h<a>[0] = "x"; %h })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @a = 1,2; my @k = 0,1; @a[@k]++; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = 1,2; @a[^2]--; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = 1,2; --@a[^2]; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = [1,2],; ++@a[0][0,1]; @a })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @a = [1,2],; my $r = @a[0][0]++; ($r,@a) })).raku,
    Q｢$(1, [[2, 2],])｣;
is (e({ my @a = {a=>1},; @a[0][0] = {b=>2}; @a })).raku,
    Q｢$[{:b(2)},]｣;
is (e({ my @a = {a=>1},; @a[0][0] ~= "x"; @a })).raku,
    Q｢$["a\t1x"]｣;
is (e({ my @a = {a=>1},; @a[0][0] //= 3; @a })).raku,
    Q｢$[{:a(1)},]｣;
is (e({ my @a = {a=>1},; my @b := @a; @b[0][0] = 3; @a })).raku,
    Q｢$[3]｣;
is (e({ my @a = {a=>1},; sub f(@p) { @p[0][0] = 3 }; f(@a); @a })).raku,
    Q｢$[3]｣;
