use Test;

plan 54;

# A closure that writes an Array or Hash variable writes the one it is bound to now.

is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0] := 3 }; @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][3 6][3 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0] := 3 }; @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { @al[0,1] = 8,9 }; r(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][8 9][8 9]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { @al[0,1] = 8,9 }; r(); @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3] = 1 }; @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6 (Any) 1][5 6 (Any) 1]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3] = 1 }; @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { @al[*-1] = 0 }; r(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 0][5 0]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { @al[*-1] = 0 }; r(); @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { (temp @al[0] = 3) }; @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6][5 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { (temp @al[0] = 3) }; @al := @o; w()';
is do { my $a=[1,2]; my $o=[5,6]; my $al := $a; my &r = { $al }; my &w = { $al[0] = 9 }; r(); $al := $o; w(); join("", ($a, $o, $al,).map(*.gist)) }, '[1 2][9 6][9 6]',
    'my $a=[1,2]; my $o=[5,6]; my $al := $a; my &r = { $al }; my &w = { $al[0] = 9 }; r(); $al := $o; w()';
is do { my $a=[1,2]; my $o=[5,6]; my $al := $a; my &w = { $al[0,1] = 3,4 }; $al := $o; w(); join("", ($a, $o, $al,).map(*.gist)) }, '[1 2][3 4][3 4]',
    'my $a=[1,2]; my $o=[5,6]; my $al := $a; my &w = { $al[0,1] = 3,4 }; $al := $o; w()';
is do { my $a=[1,2]; my $o=[5,6]; my $al := $a; my &w = { $al[3] = 1 }; $al := $o; w(); join("", ($a, $o, $al,).map(*.gist)) }, '[1 2][5 6 (Any) 1][5 6 (Any) 1]',
    'my $a=[1,2]; my $o=[5,6]; my $al := $a; my &w = { $al[3] = 1 }; $al := $o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0,1] = 8,9 }; @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][8 9][8 9]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0,1] = 8,9 }; @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[*-1] = 0 }; @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 0][5 0]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[*-1] = 0 }; @al := @o; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a> := 3 }; %al := %o; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 3, b => 6}{a => 3, b => 6}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a> := 3 }; %al := %o; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al{'c'} = 4 }; %al := %o; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 5, b => 6, c => 4}{a => 5, b => 6, c => 4}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al{"c"} = 4 }; %al := %o; w()';
is do { my $a=[1,2]; my $o=[5,6]; my $al := $a; my &w = { $al[0] = 9 }; $al := $o; w(); join("", ($a, $o, $al,).map(*.gist)) }, '[1 2][9 6][9 6]',
    'my $a=[1,2]; my $o=[5,6]; my $al := $a; my &w = { $al[0] = 9 }; $al := $o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { @al[0] := 3 }; r(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][3 6][3 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { @al[0] := 3 }; r(); @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { @al[3] = 1 }; r(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6 (Any) 1][5 6 (Any) 1]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { @al[3] = 1 }; r(); @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { (temp @al[0] = 3) }; r(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6][5 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &r = { @al }; my &w = { (temp @al[0] = 3) }; r(); @al := @o; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a> = 9 }; %al := %o; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 9, b => 6}{a => 9, b => 6}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a> = 9 }; %al := %o; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a b> = 8,9 }; %al := %o; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 8, b => 9}{a => 8, b => 9}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a b> = 8,9 }; %al := %o; w()';
is do { my $a=[1,2]; my $o=[5,6]; my $al := $a; my &r = { $al }; my &w = { $al[0,1] = 3,4 }; r(); $al := $o; w(); join("", ($a, $o, $al,).map(*.gist)) }, '[1 2][3 4][3 4]',
    'my $a=[1,2]; my $o=[5,6]; my $al := $a; my &r = { $al }; my &w = { $al[0,1] = 3,4 }; r(); $al := $o; w()';
is do { my $a=[1,2]; my $o=[5,6]; my $al := $a; my &r = { $al }; my &w = { $al[3] = 1 }; r(); $al := $o; w(); join("", ($a, $o, $al,).map(*.gist)) }, '[1 2][5 6 (Any) 1][5 6 (Any) 1]',
    'my $a=[1,2]; my $o=[5,6]; my $al := $a; my &r = { $al }; my &w = { $al[3] = 1 }; r(); $al := $o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { my &i = { @al[3] = 9 }; i() }; @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6 (Any) 9][5 6 (Any) 9]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { my &i = { @al[3] = 9 }; i() }; @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al := @o; @al[3] = 9 }; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6 (Any) 9][5 6 (Any) 9]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al := @o; @al[3] = 9 }; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0,1] = 8,9 }; my &b = { @al := @o }; b(); w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][8 9][8 9]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0,1] = 8,9 }; my &b = { @al := @o }; b(); w()';
is do { my @a=1,2; my @o=5,6; my @w; for 1,2 { my @al := @a; push @w, { @al[0,1] = 8,9 }; @al := @o if $_ == 2 }; @w[1](); @w[0](); join("", (@a, @o,).map(*.gist)) }, '[8 9][8 9]',
    'my @a=1,2; my @o=5,6; my @w; for 1,2 { my @al := @a; push @w, { @al[0,1] = 8,9 }; @al := @o if $_ == 2 }; @w[1](); @w[0]()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0] := 3 }; w(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[3 2][3 6][3 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0] := 3 }; w(); @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0] := 3 }; @al := @o; w(); @o = (); w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][3][3]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0] := 3 }; @al := @o; w(); @o = (); w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al := @o; @al[0]:delete }; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][(Any) 6][(Any) 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al := @o; @al[0]:delete }; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { (temp @al[0] = 3) }; w(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6][5 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { (temp @al[0] = 3) }; w(); @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { (temp @al[0] = 3) }; @al := @o; w(); @o = (); w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][(Any)][(Any)]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { (temp @al[0] = 3) }; @al := @o; w(); @o = (); w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { my &i = { @al[3] += 2 }; i() }; @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6 (Any) 2][5 6 (Any) 2]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { my &i = { @al[3] += 2 }; i() }; @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al := @o; @al[3] += 2 }; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6 (Any) 2][5 6 (Any) 2]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al := @o; @al[3] += 2 }; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3] //= 2 }; my &b = { @al := @o }; b(); w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][5 6 (Any) 2][5 6 (Any) 2]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3] //= 2 }; my &b = { @al := @o }; b(); w()';
is do { my @a=1,2; my @o=5,6; my @w; for 1,2 { my @al := @a; push @w, { @al[3] //= 2 }; @al := @o if $_ == 2 }; @w[1](); @w[0](); join("", (@a, @o,).map(*.gist)) }, '[1 2 (Any) 2][5 6 (Any) 2]',
    'my @a=1,2; my @o=5,6; my @w; for 1,2 { my @al := @a; push @w, { @al[3] //= 2 }; @al := @o if $_ == 2 }; @w[1](); @w[0]()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3]++ }; w(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2 (Any) 1][5 6 (Any) 1][5 6 (Any) 1]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3]++ }; w(); @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3]++ }; @al := @o; w(); @o = (); w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][(Any) (Any) (Any) 1][(Any) (Any) (Any) 1]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3]++ }; @al := @o; w(); @o = (); w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0..1] »+=» 1 }; @al := @o; @al := @a; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[2 3][5 6][2 3]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[0..1] »+=» 1 }; @al := @o; @al := @a; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { my &i = { cas @al[0], { 9 } }; i() }; @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][9 6][9 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { my &i = { cas @al[0], { 9 } }; i() }; @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al := @o; cas @al[0], { 9 } }; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][9 6][9 6]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al := @o; cas @al[0], { 9 } }; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3].push(1) }; w(); @al := @o; w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2 (Any) [1]][5 6 (Any) [1]][5 6 (Any) [1]]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3].push(1) }; w(); @al := @o; w()';
is do { my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3].push(1) }; @al := @o; w(); @o = (); w(); join("", (@a, @o, @al,).map(*.gist)) }, '[1 2][(Any) (Any) (Any) [1]][(Any) (Any) (Any) [1]]',
    'my @a=1,2; my @o=5,6; my @al := @a; my &w = { @al[3].push(1) }; @al := @o; w(); @o = (); w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z> = 9 }; %al := %o; %al := %a; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2, z => 9}{a => 5, b => 6}{a => 1, b => 2, z => 9}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z> = 9 }; %al := %o; %al := %a; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { my &i = { %al<a b> = 8,9 }; i() }; %al := %o; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 8, b => 9}{a => 8, b => 9}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { my &i = { %al<a b> = 8,9 }; i() }; %al := %o; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al := %o; %al<a b> = 8,9 }; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 8, b => 9}{a => 8, b => 9}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al := %o; %al<a b> = 8,9 }; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a> := 3 }; my &b = { %al := %o }; b(); w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 3, b => 6}{a => 3, b => 6}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a> := 3 }; my &b = { %al := %o }; b(); w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my @w; for 1,2 { my %al := %a; push @w, { %al<a> := 3 }; %al := %o if $_ == 2 }; @w[1](); @w[0](); join("", (%a, %o,).map(*.gist)) }, '{a => 3, b => 2}{a => 3, b => 6}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my @w; for 1,2 { my %al := %a; push @w, { %al<a> := 3 }; %al := %o if $_ == 2 }; @w[1](); @w[0]()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a>:delete }; %al := %o; %al := %a; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{b => 2}{a => 5, b => 6}{b => 2}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<a>:delete }; %al := %o; %al := %a; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { my &i = { %al<z><y> = 4 }; i() }; %al := %o; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 5, b => 6, z => {y => 4}}{a => 5, b => 6, z => {y => 4}}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { my &i = { %al<z><y> = 4 }; i() }; %al := %o; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al := %o; %al<z><y> = 4 }; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 5, b => 6, z => {y => 4}}{a => 5, b => 6, z => {y => 4}}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al := %o; %al<z><y> = 4 }; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z>++ }; my &b = { %al := %o }; b(); w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{a => 5, b => 6, z => 1}{a => 5, b => 6, z => 1}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z>++ }; my &b = { %al := %o }; b(); w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my @w; for 1,2 { my %al := %a; push @w, { %al<z>++ }; %al := %o if $_ == 2 }; @w[1](); @w[0](); join("", (%a, %o,).map(*.gist)) }, '{a => 1, b => 2, z => 1}{a => 5, b => 6, z => 1}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my @w; for 1,2 { my %al := %a; push @w, { %al<z>++ }; %al := %o if $_ == 2 }; @w[1](); @w[0]()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z> //= 2 }; w(); %al := %o; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2, z => 2}{a => 5, b => 6, z => 2}{a => 5, b => 6, z => 2}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z> //= 2 }; w(); %al := %o; w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z> //= 2 }; %al := %o; w(); %o = (); w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2}{z => 2}{z => 2}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z> //= 2 }; %al := %o; w(); %o = (); w()';
is do { my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z>.push(1) }; %al := %o; %al := %a; w(); join("", (%a, %o, %al,).map(*.gist)) }, '{a => 1, b => 2, z => [1]}{a => 5, b => 6}{a => 1, b => 2, z => [1]}',
    'my %a=a=>1,b=>2; my %o=a=>5,b=>6; my %al := %a; my &w = { %al<z>.push(1) }; %al := %o; %al := %a; w()';
is do { my $a=[1,2]; my $o=[5,6]; my $al := $a; my &w = { $al[0]:delete }; w(); $al := $o; w(); join("", ($a, $o, $al,).map(*.gist)) }, '[(Any) 2][(Any) 6][(Any) 6]',
    'my $a=[1,2]; my $o=[5,6]; my $al := $a; my &w = { $al[0]:delete }; w(); $al := $o; w()';
