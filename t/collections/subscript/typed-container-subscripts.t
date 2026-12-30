use Test;

# Subscripts, slices and stores of arrays and hashes with a type.
# Each expected text is what Rakudo prints.

plan 78;

is do { my @a = {a=>1},{b=>2}; (@a[0;0].raku).gist }, '${:a(1)}',
    'my @a = {a=>1},{b=>2}; say @a[0;0].raku';
is do { my @a = {a=>1},{b=>2}; (@a[0;1].raku).gist }, 'Failure.new(exception => X::OutOfRange.new(what => "Index", got => 1, range => "0..0", comment => Any), backtrace => Backtrace.new)',
    'my @a = {a=>1},{b=>2}; say @a[0;1].raku';
is do { my @a = {a=>1},{b=>2}; (@a[*;0].raku).gist }, '(${:a(1)}, ${:b(2)})',
    'my @a = {a=>1},{b=>2}; say @a[*;0].raku';
is do { my @a = 1,2; (@a[0;1].raku).gist }, 'Failure.new(exception => X::OutOfRange.new(what => "Index", got => 1, range => "0..0", comment => Any), backtrace => Backtrace.new)',
    'my @a = 1,2; say @a[0;1].raku';
is do { my @a = 1,2; (@a[*;0].raku).gist }, '(1, 2)',
    'my @a = 1,2; say @a[*;0].raku';
is do { my @a = 1,2; (@a[*;*].raku).gist }, '(1, 2)',
    'my @a = 1,2; say @a[*;*].raku';
is do { my %h=a=>1; (%h[0;0;0].raku).gist }, '{:a(1)}',
    'my %h=a=>1; say %h[0;0;0].raku';
is do { my %h=a=>1; (%h[1;0]:exists).gist }, 'False',
    'my %h=a=>1; say %h[1;0]:exists';
is do { my %h=a=>1; ((%h[0]:k).raku).gist }, '0',
    'my %h=a=>1; say (%h[0]:k).raku';
is do { my %h=a=>1; ((%h[0]:v).raku).gist }, '{:a(1)}',
    'my %h=a=>1; say (%h[0]:v).raku';
is do { my %h=a=>1; ((%h[1]:v).raku).gist }, '()',
    'my %h=a=>1; say (%h[1]:v).raku';
is do { my %h=a=>1; ((%h[1]:exists).raku).gist }, 'Bool::False',
    'my %h=a=>1; say (%h[1]:exists).raku';
is do { my %h{Int}=1=>2; (%h[0,0].raku).gist }, '((my Any %{Int} = 1 => 2), (my Any %{Int} = 1 => 2))',
    'my %h{Int}=1=>2; say %h[0,0].raku';
is do { my %h{Int}=1=>2; (%h[*].raku).gist }, '(1 => 2,)',
    'my %h{Int}=1=>2; say %h[*].raku';
is do { my %h{Int}=1=>2; (%h[*-1].raku).gist }, '(my Any %{Int} = 1 => 2)',
    'my %h{Int}=1=>2; say %h[*-1].raku';
is do { my %h{Int}=1=>2; (%h[0..0].raku).gist }, '((my Any %{Int} = 1 => 2),)',
    'my %h{Int}=1=>2; say %h[0..0].raku';
is do { my %h{Int}=1=>2; ((%h[0]:exists).raku).gist }, 'Bool::True',
    'my %h{Int}=1=>2; say (%h[0]:exists).raku';
is do { my %h{Int}=1=>2; ((%h[1]:exists).raku).gist }, 'Bool::False',
    'my %h{Int}=1=>2; say (%h[1]:exists).raku';
is do { my %h{Int}=1=>2; ((%h[0]:v).raku).gist }, '(my Any %{Int} = 1 => 2)',
    'my %h{Int}=1=>2; say (%h[0]:v).raku';
is do { my %h{Int}=1=>2; ((%h[1]:k).raku).gist }, '()',
    'my %h{Int}=1=>2; say (%h[1]:k).raku';
is do { my %h{Int}=1=>2; %h[0]{3} = 4; (%h.raku).gist }, '(my Any %{Int} = 1 => 2, 3 => 4)',
    'my %h{Int}=1=>2; %h[0]{3} = 4; say %h.raku';
is do { my Int %h{Str}=a=>2; (%h.AT-POS(0).raku).gist }, '(my Int %{Str} = :a(2))',
    'my Int %h{Str}=a=>2; say %h.AT-POS(0).raku';
is do { my Int %h{Str}=a=>2; my $x = 0; (%h[$x].raku).gist }, '(my Int %{Str} = :a(2))',
    'my Int %h{Str}=a=>2; my $x = 0; say %h[$x].raku';
is do { my %h is Hash[Int,Str]; %h<a>=3; (%h[0].raku).gist }, '(my Int %{Str} = :a(3))',
    'my %h is Hash[Int,Str]; %h<a>=3; say %h[0].raku';
is do { my @a[3]=1,2,3; ((@a[1;0]:v).raku).gist }, '()',
    'my @a[3]=1,2,3; say (@a[1;0]:v).raku';
is do { my @a[3]=1,2,3; ((@a[1;0]:k).raku).gist }, '()',
    'my @a[3]=1,2,3; say (@a[1;0]:k).raku';
is do { my @a[3]=1,2,3; (@a[1;0]).gist }, '2',
    'my @a[3]=1,2,3; say @a[1;0]';
is do { my @a[2;2]=(1,2),(3,4); (@a[1;0;0]:exists).gist }, 'False',
    'my @a[2;2]=(1,2),(3,4); say @a[1;0;0]:exists';
is do { my @a[2;2]=(1,2),(3,4); (@a[1;0]:exists).gist }, 'True',
    'my @a[2;2]=(1,2),(3,4); say @a[1;0]:exists';
is do { my @a[2;2]=(1,2),(3,4); (@a[1;1;0]).gist }, '4',
    'my @a[2;2]=(1,2),(3,4); say @a[1;1;0]';
is do { my @a=1,2,3; ((@a[1;0]:exists).raku).gist }, 'Bool::True',
    'my @a=1,2,3; say (@a[1;0]:exists).raku';
is do { my @a=1,2,3; ((@a[1;0]:v).raku).gist }, '2',
    'my @a=1,2,3; say (@a[1;0]:v).raku';
is do { my Array[Int] @a; (@a[0;0].raku).gist }, 'Int',
    'my Array[Int] @a; say @a[0;0].raku';
is do { my Array[Int] @a; @a[0]=Array[Int].new(1); (@a[0;5].raku).gist }, 'Int',
    'my Array[Int] @a; @a[0]=Array[Int].new(1); say @a[0;5].raku';
is do { my Array[Int] @a; (@a[1;1;1].raku).gist }, 'Any',
    'my Array[Int] @a; say @a[1;1;1].raku';
is do { my Hash[Int] @a; (@a[1;1].raku).gist }, 'Any',
    'my Hash[Int] @a; say @a[1;1].raku';
is do { my Int @a; (@a[1;1].raku).gist }, 'Any',
    'my Int @a; say @a[1;1].raku';
is do { (Set[Int].new(1).new.^name).gist }, 'Set[Int]',
    'say Set[Int].new(1).new.^name';
is do { (Set[Int].new(1).new(5).raku).gist }, 'Set[Int].new(5)',
    'say Set[Int].new(1).new(5).raku';
is do { (Bag[Str].new("a").new("b").raku).gist }, 'Bag[Str].new-from-pairs("b"=>1)',
    'say Bag[Str].new("a").new("b").raku';
is do { (Mix[Str].new("a").new("b").raku).gist }, 'Mix[Str].new-from-pairs("b"=>1)',
    'say Mix[Str].new("a").new("b").raku';
is do { (SetHash[Int].new(1).new(2).raku).gist }, 'SetHash[Int].new(2)',
    'say SetHash[Int].new(1).new(2).raku';
is do { (Set[Int].new(1).deepmap({$_}).raku).gist }, 'Set[Int].new(1)',
    'say Set[Int].new(1).deepmap({$_}).raku';
is do { (Set[Int].new(1).nodemap({$_}).raku).gist }, 'Set[Int].new(1)',
    'say Set[Int].new(1).nodemap({$_}).raku';
is do { (Bag[Str].new("a").deepmap({$_+1}).raku).gist }, 'Bag[Str].new-from-pairs("a"=>2)',
    'say Bag[Str].new("a").deepmap({$_+1}).raku';
is do { (SetHash[Int].new(1).duckmap({$_}).raku).gist }, 'SetHash[Int].new(1)',
    'say SetHash[Int].new(1).duckmap({$_}).raku';
is do { (SetHash[Int].new(1).deepmap({$_}).raku).gist }, 'SetHash[Int].new(1)',
    'say SetHash[Int].new(1).deepmap({$_}).raku';
is do { (MixHash[Int].new(1).nodemap({$_*2}).raku).gist }, 'MixHash[Int].new-from-pairs(1=>2)',
    'say MixHash[Int].new(1).nodemap({$_*2}).raku';
is do { my %h{Int}; %h.STORE((1,"a")); (%h.raku).gist }, '(my Any %{Int} = 1 => "a")',
    'my %h{Int}; %h.STORE((1,"a")); say %h.raku';
is do { my Int %h; %h.STORE(("a",2)); (%h.raku).gist }, '(my Int % = :a(2))',
    'my Int %h; %h.STORE(("a",2)); say %h.raku';
is do { my %h{Int()}; %h.STORE(("1",2)); (%h.raku).gist }, '(my Any %{Int(Any)} = 1 => 2)',
    'my %h{Int()}; %h.STORE(("1",2)); say %h.raku';
is do { my %h{Any}; %h.STORE((1,2)); (%h.raku).gist }, '(my Any %{Any} = 1 => 2)',
    'my %h{Any}; %h.STORE((1,2)); say %h.raku';
is do { my UInt @a=1,2; (@a.deepmap(-*).raku).gist }, '(-1, -2)',
    'my UInt @a=1,2; say @a.deepmap(-*).raku';
is do { my Numeric @a=1,2; (@a.duckmap(-> Int $x { -$x }).raku).gist }, 'Array[Numeric].new(-1, -2)',
    'my Numeric @a=1,2; say @a.duckmap(-> Int $x { -$x }).raku';
is do { my subset P of Int where * > 0; my P @a=1,2; (@a.deepmap(-*).raku).gist }, '(-1, -2)',
    'my subset P of Int where * > 0; my P @a=1,2; say @a.deepmap(-*).raku';
is do { my Int @a=1,2; (@a.deepmap({"$_"}).raku).gist }, '("1", "2")',
    'my Int @a=1,2; say @a.deepmap({"$_"}).raku';
is do { my Cool @a=1,2; (@a>>.succ.raku).gist }, 'Array[Cool].new(2, 3)',
    'my Cool @a=1,2; say @a>>.succ.raku';
is do { my %h = a=>1; (%h[*;*].raku).gist }, '({:a(1)},)',
    'my %h = a=>1; say %h[*;*].raku';
is do { my %h = a=>1; (%h[0;*].raku).gist }, '({:a(1)},)',
    'my %h = a=>1; say %h[0;*].raku';
is do { my %h; (%h[*;0].raku).gist }, '()',
    'my %h; say %h[*;0].raku';
is do { my %h; (%h[0;0].raku).gist }, '{}',
    'my %h; say %h[0;0].raku';
is do { my %h; (%h[0;*].raku).gist }, '()',
    'my %h; say %h[0;*].raku';
is do { my Int %h; (%h[0;0].raku).gist }, '(my Int %)',
    'my Int %h; say %h[0;0].raku';
is do { my Int %h; (%h[0;*].raku).gist }, '()',
    'my Int %h; say %h[0;*].raku';
is do { my %h = a=>1; (%h[*;0;0].raku).gist }, '({:a(1)},)',
    'my %h = a=>1; say %h[*;0;0].raku';
is do { my %h = a=>1; (%h[0;1].raku).gist }, 'Failure.new(exception => X::OutOfRange.new(what => "Index", got => 1, range => "0..0", comment => Any), backtrace => Backtrace.new)',
    'my %h = a=>1; say %h[0;1].raku';
is do { my %h = a=>1; (%h[1;0].raku).gist }, 'Failure.new(exception => X::OutOfRange.new(what => "Index", got => 1, range => "0..0", comment => Any), backtrace => Backtrace.new)',
    'my %h = a=>1; say %h[1;0].raku';
is do { my @a; ((@a[*;"k"]:v).raku).gist }, '()',
    'my @a; say (@a[*;"k"]:v).raku';
is do { my @a; ((@a[0;"k"]:v).raku).gist }, '()',
    'my @a; say (@a[0;"k"]:v).raku';
is do { my @a; ((@a[0,1;"k"]:v).raku).gist }, '()',
    'my @a; say (@a[0,1;"k"]:v).raku';
is do { my %h = a=>1; (%h[*;*].elems).gist }, '1',
    'my %h = a=>1; say %h[*;*].elems';
is do { my %h = a=>1; (%h[0;*].List.raku).gist }, '({:a(1)},)',
    'my %h = a=>1; say %h[0;*].List.raku';
is do { my %h = a=>1; ((%h[*;0] ~ "x")).gist }, 'a	1x',
    'my %h = a=>1; say (%h[*;0] ~ "x")';
is do { my %h; (%h[*;0].elems).gist }, '0',
    'my %h; say %h[*;0].elems';
is do { my %h; (%h[0;*].elems).gist }, '0',
    'my %h; say %h[0;*].elems';
is do { my %h; my @a = %h[*;0]; (@a.raku).gist }, '[]',
    'my %h; my @a = %h[*;0]; say @a.raku';
is do { my %h=a=>1; my @a = %h[*;0]; (@a.raku).gist }, '[{:a(1)},]',
    'my %h=a=>1; my @a = %h[*;0]; say @a.raku';
is do { my %h=a=>1; my @a = %h[0;0]; (@a.raku).gist }, '[:a(1)]',
    'my %h=a=>1; my @a = %h[0;0]; say @a.raku';
