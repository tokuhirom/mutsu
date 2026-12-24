use Test;

# `$_ := $param` in an inner block binds that block's own topic. The outer one
# keeps its value and stays writable.

plan 12;

sub bare($y) { $_ = 1; { $_ := $y }; my $kept = $_; $_ = 3; "$kept $_" }
is bare(2), '1 3', 'a bare block';
sub twice($y) { $_ = 1; { $_ := $y }; { $_ := $y; }; $_ }
is twice(2), 1, 'two blocks that bind it';
sub in-if($y) { $_ = 1; if 1 { $_ := $y }; $_ = 3; $_ }
is in-if(2), 3, 'an if';
sub in-else($y) { $_ = 1; if 0 { } else { $_ := $y }; $_ = 3; $_ }
is in-else(2), 3, 'an else';
sub in-unless($y) { $_ = 1; unless 0 { $_ := $y }; $_ = 3; $_ }
is in-unless(2), 3, 'an unless';
sub in-while($y) { $_ = 1; my $n = 1; while $n-- { $_ := $y }; $_ = 3; $_ }
is in-while(2), 3, 'a while';
sub in-loop($y) { $_ = 1; loop (my $i = 0; $i < 2; $i++) { $_ := $y }; $_ = 3; $_ }
is in-loop(2), 3, 'a loop';
sub in-repeat($y) { $_ = 1; my $n = 1; repeat { $_ := $y } while $n--; $_ = 3; $_ }
is in-repeat(2), 3, 'a repeat';
my &pointy = -> $y { $_ = 1; { $_ := $y }; $_ = 3; $_ };
is pointy(2), 3, 'in a pointy block';

sub inside($y) { { $_ := $y; $_ = 3 } }
dies-ok { inside(2) }, 'inside the block the bound topic is read-only';
sub outer($y) { $_ := $y; { $_ := 5 }; $_ = 3 }
dies-ok { outer(2) }, 'an outer topic that was read-only stays so';
sub leaves($y) { $_ = 1; try { { $_ := $y; die }; 1 }; $_ = 3; $_ }
is leaves(2), 3, 'a block left by an exception';
