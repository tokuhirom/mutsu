use Test;

plan 71;

# Arrays copy the containers that a loop collects; tails that are a declaration in parentheses or a dynamic variable hand out theirs.

is do { my %h; my $r = [do for 1..3 { %h<zz> }]; $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my $r = [do for 1..3 { %h<zz> }]; $r[0]++';
is do { my @a; my $r = [do for 1..3 { @a[1] }]; $r[0]++; join("", ($r, @a,).map(*.gist)) }, '[1 (Any) (Any)][]',
    'my @a; my $r = [do for 1..3 { @a[1] }]; $r[0]++';
is do { my %h; my @r; @r.push(|(do for 1..3 { %h<zz> })); @r[0]++; join("", (@r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my @r; @r.push(|(do for 1..3 { %h<zz> })); @r[0]++';
is do { my %h; my @r; @r.append(do for 1..3 { %h<zz> }); @r[0]++; join("", (@r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my @r; @r.append(do for 1..3 { %h<zz> }); @r[0]++';
is do { my %h; my @r; @r.unshift(|(do for 1..3 { %h<zz> })); @r[0]++; join("", (@r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my @r; @r.unshift(|(do for 1..3 { %h<zz> })); @r[0]++';
is do { my %h; my @r; @r.push(%h<zz>); @r[0]++; join("", (@r, %h,).map(*.gist)) }, '[1]{}',
    'my %h; my @r; @r.push(%h<zz>); @r[0]++';
is do { my %h; my @r = 0, |(do for 1..3 { %h<zz> }); @r[1]++; join("", (@r, %h,).map(*.gist)) }, '[0 1 (Any) (Any)]{}',
    'my %h; my @r = 0, |(do for 1..3 { %h<zz> }); @r[1]++';
is do { my %h; my @r = [do for 1..3 { %h<zz> }], 2; @r[0][0]++; join("", (@r, %h,).map(*.gist)) }, '[[1 (Any) (Any)] 2]{}',
    'my %h; my @r = [do for 1..3 { %h<zz> }], 2; @r[0][0]++';
is do { my %h; my %r = a => [do for 1..3 { %h<zz> }]; %r<a>[0]++; join("", (%r, %h,).map(*.gist)) }, '{a => [1 (Any) (Any)]}{}',
    'my %h; my %r = a => [do for 1..3 { %h<zz> }]; %r<a>[0]++';
is do { my %h; my $r = [(%h<zz>, %h<y>)]; $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any)]{}',
    'my %h; my $r = [(%h<zz>, %h<y>)]; $r[0]++';
is do { my %h; my $r = [%h<zz>, %h<y>]; $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any)]{}',
    'my %h; my $r = [%h<zz>, %h<y>]; $r[0]++';
is do { my %h; my $r = (do for 1..3 { %h<zz> }).Array; $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my $r = (do for 1..3 { %h<zz> }).Array; $r[0]++';
is do { my %h; my $r = Array.new(do for 1..3 { %h<zz> }); $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my $r = Array.new(do for 1..3 { %h<zz> }); $r[0]++';
is do { my %h; my $r = (do for 1..3 { %h<zz> }).List.Array; $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my $r = (do for 1..3 { %h<zz> }).List.Array; $r[0]++';
is do { my %h; my @r = (do for 1..3 { %h<zz> }).List; @r[0]++; join("", (@r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my @r = (do for 1..3 { %h<zz> }).List; @r[0]++';
is do { my %h; my $r = [|(do for 1..3 { %h<zz> })]; $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my $r = [|(do for 1..3 { %h<zz> })]; $r[0]++';
is do { my %h; my $r = [gather { for 1..3 { take %h<zz> } }]; $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my $r = [gather { for 1..3 { take %h<zz> } }]; $r[0]++';
is do { my %h; my $r = [(1..3).map: { %h<zz> }]; $r[0]++; join("", ($r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my $r = [(1..3).map: { %h<zz> }]; $r[0]++';
is do { my %h; my @r[3] = do for 1..3 { %h<zz> }; @r[0]++; join("", (@r, %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; my @r[3] = do for 1..3 { %h<zz> }; @r[0]++';
is do { my %h; my %r = do for 1..2 { $_ => %h<zz> }; %r<1>++; join("", (%r<1>, %h,).map(*.gist)) }, '1{}',
    'my %h; my %r = do for 1..2 { $_ => %h<zz> }; %r<1>++';
is do { my %h; sub f(*@r) { @r[0]++; @r }; join("", (f(do for 1..3 { %h<zz> }), %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; sub f(*@r) { @r[0]++; @r }';
is do { my %h; sub f(@r is copy) { @r[0]++; @r }; join("", (f(do for 1..3 { %h<zz> }), %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'my %h; sub f(@r is copy) { @r[0]++; @r }';
is do { my %h; my $r = [do for 1..3 { %h<zz> }]; $r[0] = 7; join("", ($r, %h,).map(*.gist)) }, '[7 (Any) (Any)]{}',
    'my %h; my $r = [do for 1..3 { %h<zz> }]; $r[0] = 7';
is do { my %h; my $r = [do for 1..3 { %h<zz> }]; $r[0] ~= "x"; $r[1] //= 5; $r[2] .= new; join("", ($r, %h,).map(*.gist)) }, '[x 5 Any.new]{}',
    'my %h; my $r = [do for 1..3 { %h<zz> }]; $r[0] ~= "x"; $r[1] //= 5; $r[2] .= new';
is do { my %h; my $r = [do for 1..3 { %h<zz> }]; $_ = 4 for $r[1]; my $x := $r[2]; $x = 5; join("", ($r[1,2], %h,).map(*.gist)) }, '(4 5){}',
    'my %h; my $r = [do for 1..3 { %h<zz> }]; $_ = 4 for $r[1]; my $x := $r[2]; $x = 5';
is do { my $r := do for 1, 2 { { (my $q = 3) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { { (my $q = 3) } }; $r[0] = 7';
is do { my $r := do for 1, 2 { if $_ { (my $q = 3) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { if $_ { (my $q = 3) } }; $r[0] = 7';
is do { my $r := do for 1, 2 { if $_ > 1 { (my $q = 3) } else { (my $z = 4) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { if $_ > 1 { (my $q = 3) } else { (my $z = 4) } }; $r[0] = 7';
is do { my $r := do for 1, 2 { given $_ { (my $q = 3) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { given $_ { (my $q = 3) } }; $r[0] = 7';
is do { my $r := do for 1, 2 { do { (my $q = 3) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { do { (my $q = 3) } }; $r[0] = 7';
is do { my $r := do for 1, 2 { with $_ { (my $q = 3) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { with $_ { (my $q = 3) } }; $r[0] = 7';
is do { my $r := do for 1, 2 { unless 0 { (my $q = 3) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { unless 0 { (my $q = 3) } }; $r[0] = 7';
is do { my $r := do for 1, 2 { { { (my $q = 3) } } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { { { (my $q = 3) } } }; $r[0] = 7';
is do { my $r := do for 1, 2 { { my $q = 3 } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { { my $q = 3 } }; $r[0] = 7';
is do { my $r := do for 1, 2 { { my $q = 3; $q } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { { my $q = 3; $q } }; $r[0] = 7';
is do { my $r := do for 1, 2 { { my $q = 3; ($q) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { { my $q = 3; ($q) } }; $r[0] = 7';
is do { my $r := do for 1, 2 { { (my @q = 3) } }; $r[0][0] = 7; ($r).gist }, '([7] [3])',
    'my $r := do for 1, 2 { { (my @q = 3) } }; $r[0][0] = 7';
is do { my $r := do for 1, 2 { try { (my $q = 3) } }; $r[0] = 7; ($r).gist }, '(7 3)',
    'my $r := do for 1, 2 { try { (my $q = 3) } }; $r[0] = 7';
is do { my @a = 1,2; my $r := do for @a { my $*q = $_; $*q }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[1 2]',
    'my @a = 1,2; my $r := do for @a { my $*q = $_; $*q }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { my $*q = $_ }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[1 2]',
    'my @a = 1,2; my $r := do for @a { my $*q = $_ }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { my $*q := $_; $*q }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[9 2]',
    'my @a = 1,2; my $r := do for @a { my $*q := $_; $*q }; $r[0] = 9';
is do { my @a = 1,2; my $*q = 5; my $r := do for @a { $*q }; $r[0] = 9; join("", ($r, $*q,).map(*.gist)) }, '(9 9)9',
    'my @a = 1,2; my $*q = 5; my $r := do for @a { $*q }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { our $q = $_; $q }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 9)[1 2]',
    'my @a = 1,2; my $r := do for @a { our $q = $_; $q }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { state $q = $_; $q }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 9)[1 2]',
    'my @a = 1,2; my $r := do for @a { state $q = $_; $q }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { my $*q = $_; ($*q) }; $r[0] = 9; join("", ($r, @a,).map(*.gist)) }, '(9 2)[1 2]',
    'my @a = 1,2; my $r := do for @a { my $*q = $_; ($*q) }; $r[0] = 9';
is do { my @a = 1,2; my $r := do for @a { my @*q = $_, 1; @*q }; $r[0][0] = 9; join("", ($r, @a,).map(*.gist)) }, '([9 1] [2 1])[1 2]',
    'my @a = 1,2; my $r := do for @a { my @*q = $_, 1; @*q }; $r[0][0] = 9';
is do { my @a = 1,2; my $r := do for @a { my $q = "a$_"; $q }; join("", ($r[0].VAR.name, $r[1].VAR.^name,).map(*.gist)) }, '$qScalar',
    'my @a = 1,2; my $r := do for @a { my $q = "a$_"; $q }';
is do { my @a = 1,2; my $r := do for @a { my $q is default(4) = $_; $q }; $r[0] = Nil; join("", ($r[0], $r[0].VAR.name,).map(*.gist)) }, '4$q',
    'my @a = 1,2; my $r := do for @a { my $q is default(4) = $_; $q }; $r[0] = Nil';
is do { my @a = 1,2; my $r := do for @a { my $q = $_; $q = Nil; $q }; join("", ($r, $r[0].VAR.name,).map(*.gist)) }, '((Any) (Any))$q',
    'my @a = 1,2; my $r := do for @a { my $q = $_; $q = Nil; $q }';
is do { my @a = 1,2; my @l = do for @a { my $q = $_; $q }; (@l[0].VAR.name).gist }, '@l',
    'my @a = 1,2; my @l = do for @a { my $q = $_; $q }';
is do { my $*q=1; my $r := do { $*q }; $r = 5; ($*q).gist }, '5',
    'my $*q=1; my $r := do { $*q }; $r = 5';
is do { my $*q=1; my $r := (if 1 { $*q }); $r = 5; ($*q).gist }, '5',
    'my $*q=1; my $r := (if 1 { $*q }); $r = 5';
is do { my $*q=1; my $r = ($*q, 1); $r[0] = 5; ($*q).gist }, '5',
    'my $*q=1; my $r = ($*q, 1); $r[0] = 5';
is do { my $*q=1; my $r := (1 ?? $*q !! 0); $r = 5; ($*q).gist }, '5',
    'my $*q=1; my $r := (1 ?? $*q !! 0); $r = 5';
is do { my $*q=1; sub f is rw { $*q }; f() = 5; ($*q).gist }, '5',
    'my $*q=1; sub f is rw { $*q }; f() = 5';
is do { my $*q=1; my $r := do given 1 { $*q }; $r = 5; ($*q).gist }, '5',
    'my $*q=1; my $r := do given 1 { $*q }; $r = 5';
is do { my $*q=1; $_++ for $*q; ($*q).gist }, '2',
    'my $*q=1; $_++ for $*q';
is do { my $*q=1; sub f($x is rw) { $x = 5 }; f($*q); ($*q).gist }, '5',
    'my $*q=1; sub f($x is rw) { $x = 5 }; f($*q)';
is do { my $*q=1; my \x = $*q; x = 5; ($*q).gist }, '5',
    'my $*q=1; my x = $*q; x = 5';
is do { my $*q=1; my @a := ($*q,); @a[0] = 5; ($*q).gist }, '5',
    'my $*q=1; my @a := ($*q,); @a[0] = 5';
is do { my $*q=1; my &f = { $*q }; f() = 5; ($*q).gist }, '5',
    'my $*q=1; my &f = { $*q }; f() = 5';
is do { my $r := do { (my $q = 3) }; $r = 7; ($r).gist }, '7',
    'my $r := do { (my $q = 3) }; $r = 7';
is do { my $r := (if 1 { (my $q = 3) }); $r = 7; ($r).gist }, '7',
    'my $r := (if 1 { (my $q = 3) }); $r = 7';
is do { sub f is rw { (my $q = 3) }; ((f() = 7)).gist }, '7',
    'sub f is rw { (my $q = 3) }';
is do { my %h; my %c = a => 1; %c<b> := %h<zz>; my %d = %c; %d<b> = 5; join("", (%d.sort, %h,).map(*.gist)) }, '(a => 1 b => 5){}',
    'my %h; my %c = a => 1; %c<b> := %h<zz>; my %d = %c; %d<b> = 5';
is do { my %h; my @c = 1; @c[1] := %h<zz>; my @d = @c; @d[1] = 5; join("", (@d, @c, %h,).map(*.gist)) }, '[1 5][1 (Any)]{}',
    'my %h; my @c = 1; @c[1] := %h<zz>; my @d = @c; @d[1] = 5';
is do { my %h; my $l = (%h<zz>, 1); my @d; @d.push: |$l; @d[0] = 5; join("", (@d, %h,).map(*.gist)) }, '[5 1]{}',
    'my %h; my $l = (%h<zz>, 1); my @d; @d.push: |$l; @d[0] = 5';
is do { my %h; my $l = (%h<zz>, 1); my @d; @d.push: $l; @d[0][0] = 5; join("", (@d, %h,).map(*.gist)) }, '[(5 1)]{zz => 5}',
    'my %h; my $l = (%h<zz>, 1); my @d; @d.push: $l; @d[0][0] = 5';
is do { my @a = 1,2; my @d; @d.push(|(@a[0], @a[1])); @d[0] = 5; join("", (@d, @a,).map(*.gist)) }, '[5 2][1 2]',
    'my @a = 1,2; my @d; @d.push(|(@a[0], @a[1])); @d[0] = 5';
is do { my @a = 1,2; my @d; @d.append(@a[0], @a[1]); @d[0] = 5; join("", (@d, @a,).map(*.gist)) }, '[5 2][1 2]',
    'my @a = 1,2; my @d; @d.append(@a[0], @a[1]); @d[0] = 5';
is do { my @a = 1,2; my @d; my $x = @d; $x.push(|(@a[0], @a[1])); @d[0] = 5; join("", (@d, @a,).map(*.gist)) }, '[5 2][1 2]',
    'my @a = 1,2; my @d; my $x = @d; $x.push(|(@a[0], @a[1])); @d[0] = 5';
