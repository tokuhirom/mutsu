use Test;

# A `Nil` stored in an element through a multi-dimensional subscript resets it
# to the element's default, a native element refuses it, and an element of a
# List, a Range, a Seq or a Map is not written. Every row was compared with
# rakudo 2026.11.

plan 82;

sub got(&code) { my $answer = code(); $answer.raku }

is got({ my @a = [1,2],[3,4]; @a[0;1] = Nil; @a }), '$[[1, Any], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;1] = Nil; @a';
is got({ my @a[2;2] = (1,2),(3,4); @a[0;1] = Nil; @a[0;1] }), 'Any', 'my @a[2;2] = (1,2),(3,4); @a[0;1] = Nil; @a[0;1]';
is got({ my Int @a[2;2] = (1,2),(3,4); @a[0;1] = Nil; @a[0;1] }), 'Int', 'my Int @a[2;2] = (1,2),(3,4); @a[0;1] = Nil; @a[0;1]';
is got({ my %h = a=>{b=>1}; %h{"a";"b"} = Nil; %h }), '${:a(${:b(Any)})}', 'my %h = a=>{b=>1}; %h{"a";"b"} = Nil; %h';
is got({ my %h; %h{"a";"b"} = Nil; %h }), '${:a(${:b(Any)})}', 'my %h; %h{"a";"b"} = Nil; %h';
is got({ my @a is default(7) = 1,2; @a[0;0] = Nil; @a }), '$[7, 2]', 'my @a is default(7) = 1,2; @a[0;0] = Nil; @a';
is got({ my @a = [1,2],[3,4]; @a[0;*] = Nil, 5; @a }), '$[[Any, 5], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;*] = Nil, 5; @a';
is got({ my @a = [1,2],[3,4]; @a[0;0,1] = Nil, Nil; @a }), '$[[Any, Any], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;0,1] = Nil, Nil; @a';
is got({ my @a = [1,2],[3,4]; (@a[0;1] = Nil).raku }), '"Any"', 'my @a = [1,2],[3,4]; (@a[0;1] = Nil).raku';
is got({ my @a = [1,2],[3,4]; my $r := @a[0;1]; $r = Nil; @a }), '$[[1, Any], [3, 4]]', 'my @a = [1,2],[3,4]; my $r := @a[0;1]; $r = Nil; @a';
is got({ my @a = [1,2],[3,4]; my $n = Nil; @a[0;1] = $n; @a }), '$[[1, Any], [3, 4]]', 'my @a = [1,2],[3,4]; my $n = Nil; @a[0;1] = $n; @a';
is got({ my @a = [1,2],[3,4]; sub n { Nil }; @a[0;1] = n(); @a }), '$[[1, Any], [3, 4]]', 'my @a = [1,2],[3,4]; sub n { Nil }; @a[0;1] = n(); @a';
is got({ my $a = [[1,2],[3,4]]; $a[0;1] = Nil; $a }), '$[[1, Any], [3, 4]]', 'my $a = [[1,2],[3,4]]; $a[0;1] = Nil; $a';
is got({ class A { has @.x = [1,2],; method m { @!x[0;1] = Nil; @!x } }; A.new.m }), '$[[1, Any],]', 'class A { has @.x = [1,2],; method m { @!x[0;1] = Nil; @!x } }; A.new.m';
throws-like { my int @a[2;2] = (1,2),(3,4); @a[0;1] = Nil; @a[0;1] }, Exception, 'my int @a[2;2] = (1,2),(3,4); @a[0;1] = Nil; @a[0;1]';
is got({ my @a = [1,2],[3,4]; @a[0;1] //= Nil; @a }), '$[[1, 2], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;1] //= Nil; @a';
is got({ my @i = 0,1; my @a = [1,2],[3,4]; @a[||@i] = Nil; @a }), '$[Any, Any]', 'my @i = 0,1; my @a = [1,2],[3,4]; @a[||@i] = Nil; @a';
is got({ my @a; @a[1;1] = Nil; @a }), '$[Any, [Any, Any]]', 'my @a; @a[1;1] = Nil; @a';
is got({ my @a = [1,2],[3,4]; @a[0;1] := Nil; @a }), '$[[1, Nil], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;1] := Nil; @a';
is got({ my @a = [1,2],[3,4]; @a[0;1].=new(3); @a }), '$[[1, 3], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;1].=new(3); @a';
is got({ my %h{Int} = 1=>{b=>1}; %h{1;"b"} = Nil; %h }), '$(my Any %{Int} = 1 => ${:b(Any)})', 'my %h{Int} = 1=>{b=>1}; %h{1;"b"} = Nil; %h';
is got({ my @a[2;2]; @a = (Nil, 1), (2, Nil); @a[0;0] }), 'Any', 'my @a[2;2]; @a = (Nil, 1), (2, Nil); @a[0;0]';
throws-like { my int @a[2;2] = (1,2),(3,4); @a[0;*] = Nil; @a }, Exception, 'my int @a[2;2] = (1,2),(3,4); @a[0;*] = Nil; @a';
throws-like { my int @a[2;2] = (1,2),(3,4); @a[0;*] = 5; @a }, Exception, 'my int @a[2;2] = (1,2),(3,4); @a[0;*] = 5; @a';
throws-like { my int @a[2;2] = (1,2),(3,4); @a[0;1] = Int; @a }, Exception, 'my int @a[2;2] = (1,2),(3,4); @a[0;1] = Int; @a';
is got({ my @a[2;2]; @a.ASSIGN-POS(0, 1, Nil).raku ~ @a.raku }), '"AnyArray.new(:shape(2, 2), [Any, Any], [Any, Any])"', 'my @a[2;2]; @a.ASSIGN-POS(0, 1, Nil).raku ~ @a.raku';
is got({ my @a = [1,2],[3,4]; @a.ASSIGN-POS(0, 1, Nil).raku ~ @a.raku }), '"Any[[1, Any], [3, 4]]"', 'my @a = [1,2],[3,4]; @a.ASSIGN-POS(0, 1, Nil).raku ~ @a.raku';
is got({ my Int @r = 1, 2; my @a; @a[0] := @r; @a[0;1] = Nil; @r }), 'Array[Int].new(1, Int)', 'my Int @r = 1, 2; my @a; @a[0] := @r; @a[0;1] = Nil; @r';
is got({ my @r is default(5) = 1, 2; my @a; @a[0] := @r; @a[0;1] = Nil; @r }), '$[1, 5]', 'my @r is default(5) = 1, 2; my @a; @a[0] := @r; @a[0;1] = Nil; @r';
is got({ my @r is default(5) = 1, 2; my @a; @a[0] := @r; @a[0;*] = Nil; @r }), '$[5, 5]', 'my @r is default(5) = 1, 2; my @a; @a[0] := @r; @a[0;*] = Nil; @r';
throws-like { my int @r = 1, 2; my @a; @a[0] := @r; @a[0;1] = Nil; @r }, Exception, 'my int @r = 1, 2; my @a; @a[0] := @r; @a[0;1] = Nil; @r';
throws-like { my int @r = 1, 2; my @a; @a[0] := @r; @a[0;*] = Nil, 3; @r }, Exception, 'my int @r = 1, 2; my @a; @a[0] := @r; @a[0;*] = Nil, 3; @r';
is got({ my %r is default(5) = a=>1; my %h; %h<x> := %r; %h{"x";"a"} = Nil; %r }), '${:a(5)}', 'my %r is default(5) = a=>1; my %h; %h<x> := %r; %h{"x";"a"} = Nil; %r';
is got({ my Int %r = a=>1; my %h; %h<x> := %r; %h{"x";"a"} = Nil; %r }), '$(my Int % = :a(Int))', 'my Int %r = a=>1; my %h; %h<x> := %r; %h{"x";"a"} = Nil; %r';
is got({ my @a = [1,2],[3,4]; @a[0;1] = Nil; @a[0;1]:exists }), 'Bool::True', 'my @a = [1,2],[3,4]; @a[0;1] = Nil; @a[0;1]:exists';
is got({ my $x is default(8) = 1; my @a = [1,2],; @a[0][1] := $x; @a[0;1] = Nil; $x }), '8', 'my $x is default(8) = 1; my @a = [1,2],; @a[0][1] := $x; @a[0;1] = Nil; $x';
is got({ my %h = a=>{b=>1}; %h{"a";"b","c"} = Nil, 4; %h }), '${:a(${:b(Any), :c(4)})}', 'my %h = a=>{b=>1}; %h{"a";"b","c"} = Nil, 4; %h';
is got({ my %h = a=>{b=>1}; %h{"a";"b","c"} = 4,; %h }), '${:a(${:b(4), :c(Any)})}', 'my %h = a=>{b=>1}; %h{"a";"b","c"} = 4,; %h';
is got({ my %h = a=>{b=>1}; (%h{"a";"b"} = Nil).raku }), '"(Any,)"', 'my %h = a=>{b=>1}; (%h{"a";"b"} = Nil).raku';
is got({ my @a = [1,2],[3,4]; (@a[0;*] = Nil, 5).raku }), '"(Any, 5)"', 'my @a = [1,2],[3,4]; (@a[0;*] = Nil, 5).raku';
is got({ my @a[2;2]; (@a[0;1] = Nil).raku }), '"Any"', 'my @a[2;2]; (@a[0;1] = Nil).raku';
is got({ my @a = [[1,2],[3,4]],; @a[0;1;0] = Nil; @a }), '$[[[1, 2], [Any, 4]],]', 'my @a = [[1,2],[3,4]],; @a[0;1;0] = Nil; @a';
throws-like { my @a = (1,2),(3,4); @a[0;1] = Nil; @a }, Exception, 'my @a = (1,2),(3,4); @a[0;1] = Nil; @a';
is got({ my %h; %h<x>{1;2} = Nil; %h }), '${:x(${"1" => ${"2" => Any}})}', 'my %h; %h<x>{1;2} = Nil; %h';
is got({ my @a = [1,2],[3,4]; @a[0;1] = Any; @a }), '$[[1, Any], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;1] = Any; @a';
is got({ my @a = [1,2],[3,4]; @a[1;5] = Nil; @a }), '$[[1, 2], [3, 4, Any, Any, Any, Any]]', 'my @a = [1,2],[3,4]; @a[1;5] = Nil; @a';
is got({ my @a = [1,2],[3,4]; @a[0;1] = Empty; @a }), '$[[1, Empty], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;1] = Empty; @a';
is got({ my %h{Int;Int}; %h{1;2} = Nil; %h{1;2} }), 'Any', 'my %h{Int;Int}; %h{1;2} = Nil; %h{1;2}';
is got({ my @a = [1,2],[3,4]; (@a[0;1], my $z) = Nil, 5; @a }), '$[[1, Any], [3, 4]]', 'my @a = [1,2],[3,4]; (@a[0;1], my $z) = Nil, 5; @a';
is got({ my @a = [1,2],[3,4]; @a[0;1] ||= Nil; @a[0;1] = Nil; @a[0;1] //= 6; @a }), '$[[1, 6], [3, 4]]', 'my @a = [1,2],[3,4]; @a[0;1] ||= Nil; @a[0;1] = Nil; @a[0;1] //= 6; @a';
throws-like { my Int:D @r = 1, 2; my @a; @a[0] := @r; @a[0;1] = Nil; @r }, Exception, 'my Int:D @r = 1, 2; my @a; @a[0] := @r; @a[0;1] = Nil; @r';
is got({ my @a = [1,2],[3,4]; my $o = class { has $.a }.new(:@a); $o.a[0;1] = Nil; $o.a }), '$[[1, Any], [3, 4]]', 'my @a = [1,2],[3,4]; my $o = class { has $.a }.new(:@a); $o.a[0;1] = Nil; $o.a';
is got({ my @a = [1,2],[3,4]; sub f { @a }; f()[0;1] = Nil; f()[1;*] = 7; @a }), '$[[1, Any], [7, Any]]', 'my @a = [1,2],[3,4]; sub f { @a }; f()[0;1] = Nil; f()[1;*] = 7; @a';
throws-like { my @a = (1,2),(3,4); @a[0;5] = 5; @a }, Exception, 'my @a = (1,2),(3,4); @a[0;5] = 5; @a';
throws-like { my @a = (1,2),(3,4); @a[0;*] = 5,6; @a }, Exception, 'my @a = (1,2),(3,4); @a[0;*] = 5,6; @a';
throws-like { my @a = (1,2),(3,4); @a[*;0] = 5,6; @a }, Exception, 'my @a = (1,2),(3,4); @a[*;0] = 5,6; @a';
is got({ my $x=1; my @a = ($x,2),(3,4); @a[0;0] = 5; $x }), '5', 'my $x=1; my @a = ($x,2),(3,4); @a[0;0] = 5; $x';
is got({ my @a = (1,[2,3]),(3,4); @a[0;1;0] = 5; @a }), '$[(1, [5, 3]), (3, 4)]', 'my @a = (1,[2,3]),(3,4); @a[0;1;0] = 5; @a';
throws-like { my $l = (1,2); $l[0] = 5; $l }, Exception, 'my $l = (1,2); $l[0] = 5; $l';
throws-like { my $l = (1,(2,3)); $l[1;0] = 5; $l }, Exception, 'my $l = (1,(2,3)); $l[1;0] = 5; $l';
throws-like { my $l = (1,[2,3]); $l[0;0] = 5; $l }, Exception, 'my $l = (1,[2,3]); $l[0;0] = 5; $l';
is got({ my @a = 1,2; @a[0;0] = Nil; @a }), '$[Any, 2]', 'my @a = 1,2; @a[0;0] = Nil; @a';
is got({ my @a = 1,2; @a[0;0;0] = Nil; @a }), '$[Any, 2]', 'my @a = 1,2; @a[0;0;0] = Nil; @a';
is got({ my @a = 1,2; @a[*;0] = Nil,Nil; @a }), '$[Any, Any]', 'my @a = 1,2; @a[*;0] = Nil,Nil; @a';
throws-like { my @a = 1,2; @a[0;1] = Nil; @a }, Exception, 'my @a = 1,2; @a[0;1] = Nil; @a';
throws-like { my %h = a=>(1,2); %h<a>[0;0] = 3; %h }, Exception, 'my %h = a=>(1,2); %h<a>[0;0] = 3; %h';
throws-like { my %h = a=>(1,2); %h<a>[0] = 3; %h }, Exception, 'my %h = a=>(1,2); %h<a>[0] = 3; %h';
throws-like { my @a = 1..3, 4..6; @a[0;1] = 3; @a }, Exception, 'my @a = 1..3, 4..6; @a[0;1] = 3; @a';
throws-like { my @a = (1,2).Seq,; @a[0;1] = 3; @a }, Exception, 'my @a = (1,2).Seq,; @a[0;1] = 3; @a';
throws-like { my @a = Map.new((a=>1)),; @a[0]{"a"} = 3; @a }, Exception, 'my @a = Map.new((a=>1)),; @a[0]{"a"} = 3; @a';
throws-like { my %h = x=>Map.new((a=>1)); %h{"x";"a"} = 3; %h }, Exception, 'my %h = x=>Map.new((a=>1)); %h{"x";"a"} = 3; %h';
throws-like { my @a = 1..3,; @a[0][1] = 3; @a }, Exception, 'my @a = 1..3,; @a[0][1] = 3; @a';
throws-like { my %h = x=>Map.new((a=>1)); %h{"x";"b"} = 3; %h }, Exception, 'my %h = x=>Map.new((a=>1)); %h{"x";"b"} = 3; %h';
throws-like { my %h = x=>Map.new((a=>1)); %h<x><b> = 3; %h }, Exception, 'my %h = x=>Map.new((a=>1)); %h<x><b> = 3; %h';
throws-like { my $s = (1,2).Seq; my @a; @a[0] = $s; @a[0][1] = 3; @a }, Exception, 'my $s = (1,2).Seq; my @a; @a[0] = $s; @a[0][1] = 3; @a';
is got({ my $l = ([1,2],[3,4]); $l[0][1] = 9; $l }), '$([1, 9], [3, 4])', 'my $l = ([1,2],[3,4]); $l[0][1] = 9; $l';
is got({ my @a = ([1,2],[3,4]),; @a[0;1;0] = 9; @a }), '$[([1, 2], [9, 4]),]', 'my @a = ([1,2],[3,4]),; @a[0;1;0] = 9; @a';
is got({ my $m = Map.new((a=>[1,2])); my %h = m => $m; %h<m><a>[0] = 9; %h }), '${:m($(Map.new((:a([9, 2])))))}', 'my $m = Map.new((a=>[1,2])); my %h = m => $m; %h<m><a>[0] = 9; %h';
throws-like { my %h; %h<m>[0;1] = 9; %h }, Exception, 'my %h; %h<m>[0;1] = 9; %h';
is got({ my @a = [1,2],[3,4]; for @a { .[0] = Nil }; @a }), '$[[Any, 2], [Any, 4]]', 'my @a = [1,2],[3,4]; for @a { .[0] = Nil }; @a';
throws-like { my int @i[2] = 1,2; @i[1] = Nil; @i }, Exception, 'my int @i[2] = 1,2; @i[1] = Nil; @i';
is got({ my Int @i = 1,2; @i[0;0] = Nil; @i }), 'Array[Int].new(Int, 2)', 'my Int @i = 1,2; @i[0;0] = Nil; @i';
