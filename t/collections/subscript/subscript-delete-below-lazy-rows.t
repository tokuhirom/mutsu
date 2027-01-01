use Test;

plan 55;

# `:delete` of an element below a lazy array, and negative indices, in a subscript of several dimensions

is do { my @r = lazy 1..4; my @a = [0], @r.item; my $d = @a[1;1]:delete; join("", ($d, @a[1][^4].raku,).map(*.gist)) }, '2(1, Any, 3, 4)',
    'my @r = lazy 1..4; my @a = [0], @r.item; my $d = @a[1;1]:delete';
is do { my @r = lazy 1..4; my @a = [0], @r.item; my @d = @a[1;0,1]:delete; join("", (@d, @a[1][^4].raku,).map(*.gist)) }, '[1 2](Any, Any, 3, 4)',
    'my @r = lazy 1..4; my @a = [0], @r.item; my @d = @a[1;0,1]:delete';
is do { my @r = lazy 1..4; my @a = [0], @r.item; my $d = @a[1;0]:delete; join("", ($d, @a[1][^4].raku,).map(*.gist)) }, '1(Any, 2, 3, 4)',
    'my @r = lazy 1..4; my @a = [0], @r.item; my $d = @a[1;0]:delete';
is do { my @r = lazy 1..4; my @a = [0], @r.item; my $d = @a[1;3]:delete; join("", ($d, @a[1][^4].raku,).map(*.gist)) }, '4(1, 2, 3, Any)',
    'my @r = lazy 1..4; my @a = [0], @r.item; my $d = @a[1;3]:delete';
is do { my @r = lazy 1..4; my @a = [0], @r.item; my $d = @a[1;7]:delete; (@a[1][^4].raku).gist }, '(1, 2, 3, 4)',
    'my @r = lazy 1..4; my @a = [0], @r.item; my $d = @a[1;7]:delete';
is do { my @r = lazy 1..*; my @a = [0], @r.item; my $d = @a[1;2]:delete; join("", ($d, @a[1][^5].raku,).map(*.gist)) }, '3(1, 2, Any, 4, 5)',
    'my @r = lazy 1..*; my @a = [0], @r.item; my $d = @a[1;2]:delete';
is do { my @a = [1,2],[3,4]; my $d = @a[1;1]:delete; join("", ($d, @a.raku,).map(*.gist)) }, '4[[1, 2], [3]]',
    'my @a = [1,2],[3,4]; my $d = @a[1;1]:delete';
is do { my @a = [1,2],[3,4]; my $d = @a[1;0]:delete; join("", ($d, @a.raku,).map(*.gist)) }, '3[[1, 2], [Any, 4]]',
    'my @a = [1,2],[3,4]; my $d = @a[1;0]:delete';
is do { my @a = [1,2],[3,4]; my @d = @a[1;0,1]:delete; join("", (@d, @a.raku,).map(*.gist)) }, '[3 4][[1, 2], []]',
    'my @a = [1,2],[3,4]; my @d = @a[1;0,1]:delete';
is do { my @a = [1,2],[3,4]; my @d = @a[1;1,0]:delete; join("", (@d, @a.raku,).map(*.gist)) }, '[4 3][[1, 2], []]',
    'my @a = [1,2],[3,4]; my @d = @a[1;1,0]:delete';
is do { my @a = [1,2],[3,4]; my @d = @a[1;*]:delete; join("", (@d, @a.raku,).map(*.gist)) }, '[3 4][[1, 2], []]',
    'my @a = [1,2],[3,4]; my @d = @a[1;*]:delete';
is do { my @a = [1,2],[3,4]; my @d = @a[*;1]:delete; join("", (@d, @a.raku,).map(*.gist)) }, '[2 4][[1], [3]]',
    'my @a = [1,2],[3,4]; my @d = @a[*;1]:delete';
is do { my @a = [1,2],[3,4]; my @d = @a[*;*]:delete; join("", (@d, @a.raku,).map(*.gist)) }, '[1 2 3 4][[], []]',
    'my @a = [1,2],[3,4]; my @d = @a[*;*]:delete';
is do { my @a = [1,Any,2],[3,4]; my $d = @a[0;2]:delete; join("", ($d, @a.raku,).map(*.gist)) }, '2[[1, Any], [3, 4]]',
    'my @a = [1,Any,2],[3,4]; my $d = @a[0;2]:delete';
is do { my @a = [1,Any,Any],[3,4]; my $d = @a[0;0]:delete; join("", ($d, @a.raku,).map(*.gist)) }, '1[[Any, Any, Any], [3, 4]]',
    'my @a = [1,Any,Any],[3,4]; my $d = @a[0;0]:delete';
is do { my @a = [1,Any,2],; @a[0][1]:delete; my $d = @a[0;2]:delete; join("", ($d, @a.raku,).map(*.gist)) }, '2[[1],]',
    'my @a = [1,Any,2],; @a[0][1]:delete; my $d = @a[0;2]:delete';
is do { my @a = [[1,2],[3,4]],; my $d = @a[0;1;1]:delete; join("", ($d, @a.raku,).map(*.gist)) }, '4[[[1, 2], [3]],]',
    'my @a = [[1,2],[3,4]],; my $d = @a[0;1;1]:delete';
is do { my Int @r = 1,2,3; my @a = [0], @r; my $d = @a[1;2]:delete; join("", ($d, @r.raku,).map(*.gist)) }, '3Array[Int].new(1, 2)',
    'my Int @r = 1,2,3; my @a = [0], @r; my $d = @a[1;2]:delete';
is do { my Int @r = 1,2,3; my @a = [0], @r; my $d = @a[1;1]:delete; join("", ($d, @r.elems,).map(*.gist)) }, '23',
    'my Int @r = 1,2,3; my @a = [0], @r; my $d = @a[1;1]:delete';
is do { my @r is default(7) = 1,2,3; my @a = [0], @r; my $d = @a[1;2]:delete; join("", ($d, @r.elems,).map(*.gist)) }, '32',
    'my @r is default(7) = 1,2,3; my @a = [0], @r; my $d = @a[1;2]:delete';
is do { my @r = lazy 1..4; my @a = [0], @r.item; my @d = @a[*;0]; (@d).gist }, '[0 1]',
    'my @r = lazy 1..4; my @a = [0], @r.item; my @d = @a[*;0]';
is do { my @r = lazy 1..4; my @a = [0], @r.item; my @d = @a[*;2]; (@d).gist }, '[(Any) 3]',
    'my @r = lazy 1..4; my @a = [0], @r.item; my @d = @a[*;2]';
is do { my @r = lazy 1..4; my @a = [0], @r.item; my @d = @a[0,1;2]; (@d).gist }, '[(Any) 3]',
    'my @r = lazy 1..4; my @a = [0], @r.item; my @d = @a[0,1;2]';
is do { my @a = [1,2],[3,4]; (@a[1;-1]:exists).gist }, 'False',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[1;-1]:k).gist }, '()',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[1;-1]:v).gist }, '()',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[1;-1]:p).gist }, '()',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[1;-1]:kv).gist }, '()',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; ((@a[1;0,-1]:k)).gist }, '((1 0))',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; ((@a[-1;0]:exists)).gist }, 'False',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; my $d = (try { @a[1;-1] }); ($!.^name).gist }, 'X::OutOfRange',
    'my @a = [1,2],[3,4]; my $d = (try { @a[1;-1] })';
is do { my @a = [1,2],[3,4]; (@a[1;-1].^name).gist }, 'Failure',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[*;-1].elems).gist }, '2',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; my $d = @a[1;*-1]:delete; join("", ($d, @a.raku,).map(*.gist)) }, '(4)[[1, 2], [3]]',
    'my @a = [1,2],[3,4]; my $d = @a[1;*-1]:delete';
is do { my @a = [1,2],[3,4]; my $d = @a[*-1;0]:delete; join("", ($d, @a.raku,).map(*.gist)) }, '(3)[[1, 2], [Any, 4]]',
    'my @a = [1,2],[3,4]; my $d = @a[*-1;0]:delete';
is do { my @a = [1,2],[3,4]; join("", (@a[1;*-1]:exists, @a[1;*-1]:k,).map(*.gist)) }, '(True)((1 1))',
    'my @a = [1,2],[3,4]';
is do { my %h = a => [1,2]; ((%h{"a";-1}:exists)).gist }, 'False',
    'my %h = a => [1,2]';
is do { my @a = [1,2],[3,4]; (@a[-1;0].^name).gist }, 'Failure',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[1;0,-1].map(*.^name)).gist }, '(Int Failure)',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[*;-1].map(*.^name)).gist }, '(Failure Failure)',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[0,1;-1].map(*.^name)).gist }, '(Failure Failure)',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[0,-1;0].map(*.^name)).gist }, '(Int Failure)',
    'my @a = [1,2],[3,4]';
is do { my $a = ((1,2),(3,4)); ($a[1;-1].^name).gist }, 'Failure',
    'my $a = ((1,2),(3,4))';
is do { my $a = ((1,2),(3,4)); ($a[-1;1].^name).gist }, 'Failure',
    'my $a = ((1,2),(3,4))';
is do { my @a = [1,2],[3,4]; ((@a[1;-1] // 9)).gist }, '9',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[1;-1].defined).gist }, 'False',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; my $x = @a[1;-1]; ($x.^name).gist }, 'Failure',
    'my @a = [1,2],[3,4]; my $x = @a[1;-1]';
is do { my @a = [1,2],[3,4]; sub f($x) { $x.^name }; (f(@a[1;-1])).gist }, 'Failure',
    'my @a = [1,2],[3,4]; sub f($x) { $x.^name }';
is do { my @a = [1,2],[3,4]; ((@a[1;-1],).map(*.^name)).gist }, '(Failure)',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; my $i = -1; (@a[1;$i].^name).gist }, 'Failure',
    'my @a = [1,2],[3,4]; my $i = -1';
is do { my @a = [1,2],[3,4]; (@a[1;-1.5].^name).gist }, 'Failure',
    'my @a = [1,2],[3,4]';
is do { my @a = [1,2],[3,4]; (@a[1;"-1"].^name).gist }, 'Failure',
    'my @a = [1,2],[3,4]';
is do { my @a = [[1,2],[3,4]],; (@a[0;1;-1].^name).gist }, 'Failure',
    'my @a = [[1,2],[3,4]],';
is do { my @a = [1,2],[3,4]; join("", ((try { @a[1;-1]++; 1 }), @a.raku,).map(*.gist)) }, 'Nil[[1, 2], [3, 4]]',
    'my @a = [1,2],[3,4]';
is do { my @a = 1,2; (@a[0;-1].^name).gist }, 'Failure',
    'my @a = 1,2';
