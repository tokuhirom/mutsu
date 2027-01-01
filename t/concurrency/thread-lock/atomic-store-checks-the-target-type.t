use Test;

plan 58;

# Atomic operations on a topic, a term and an element of a native array check what they store.

is do { my @*e; my Str $t = "a"; given $t { try { $_ ⚛= 5; CATCH { default { @*e.push: .^name } } } }; join("", ($t, @*e,).map(*.gist)) }, 'a[X::TypeCheck::Assignment]',
    'my @*e; my Str $t = "a"; given $t { try { $_ ⚛= 5; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Str $t = "a"; given $t { try { atomic-assign($_, 5); CATCH { default { @*e.push: .^name } } } }; join("", ($t, @*e,).map(*.gist)) }, 'a[X::TypeCheck::Assignment]',
    'my @*e; my Str $t = "a"; given $t { try { atomic-assign($_, 5); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Str $t = "a"; given $t { $_ ⚛= "b" }; join("", ($t, @*e,).map(*.gist)) }, 'b[]',
    'my @*e; my Str $t = "a"; given $t { $_ ⚛= "b" }';
is do { my @*e; my Str @t = "a","b"; for @t { try { $_ ⚛= 5; CATCH { default { @*e.push: .^name } } } }; join("", (@t, @*e,).map(*.gist)) }, '[a b][X::TypeCheck::Assignment X::TypeCheck::Assignment]',
    'my @*e; my Str @t = "a","b"; for @t { try { $_ ⚛= 5; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Str @t = "a","b"; for @t { $_ ⚛= "z" }; join("", (@t, @*e,).map(*.gist)) }, '[z z][]',
    'my @*e; my Str @t = "a","b"; for @t { $_ ⚛= "z" }';
is do { my @*e; my Str $t = "a"; sub f(\x) { try { x ⚛= 5; CATCH { default { @*e.push: .^name } } } }; f($t); join("", ($t, @*e,).map(*.gist)) }, 'a[X::TypeCheck::Assignment]',
    'my @*e; my Str $t = "a"; sub f(x) { try { x ⚛= 5; CATCH { default { @*e.push: .^name } } } }; f($t)';
is do { my @*e; my Str $t = "a"; sub f(\x) { x ⚛= "q" }; f($t); join("", ($t, @*e,).map(*.gist)) }, 'q[]',
    'my @*e; my Str $t = "a"; sub f(x) { x ⚛= "q" }; f($t)';
is do { my @*e; my Str $t = "a"; my \x = $t; try { x ⚛= 5; CATCH { default { @*e.push: .^name } } }; join("", ($t, @*e,).map(*.gist)) }, 'a[X::TypeCheck::Assignment]',
    'my @*e; my Str $t = "a"; my x = $t; try { x ⚛= 5; CATCH { default { @*e.push: .^name } } }';
is do { my @*e; my Str $t = "a"; my $x := $t; try { $x ⚛= 5; CATCH { default { @*e.push: .^name } } }; join("", ($t, @*e,).map(*.gist)) }, 'a[X::TypeCheck::Assignment]',
    'my @*e; my Str $t = "a"; my $x := $t; try { $x ⚛= 5; CATCH { default { @*e.push: .^name } } }';
is do { my @*e; my Str $t = "a"; sub f($x is rw) { try { $x ⚛= 5; CATCH { default { @*e.push: .^name } } } }; f($t); join("", ($t, @*e,).map(*.gist)) }, 'a[X::TypeCheck::Assignment]',
    'my @*e; my Str $t = "a"; sub f($x is rw) { try { $x ⚛= 5; CATCH { default { @*e.push: .^name } } } }; f($t)';
is do { my @*e; my Str $t = "a"; for $t { try { cas($_, { 5 }); CATCH { default { @*e.push: .^name } } } }; join("", ($t, @*e,).map(*.gist)) }, 'a[X::TypeCheck::Assignment]',
    'my @*e; my Str $t = "a"; for $t { try { cas($_, { 5 }); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Str $t = "a"; for $t { try { cas($_, "a", 5); CATCH { default { @*e.push: .^name } } } }; join("", ($t, @*e,).map(*.gist)) }, 'a[X::TypeCheck::Assignment]',
    'my @*e; my Str $t = "a"; for $t { try { cas($_, "a", 5); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my num @x = 1e0, 2e0; for @x { try { $_ ⚛= "zz"; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 2][X::AdHoc X::AdHoc]',
    'my @*e; my num @x = 1e0, 2e0; for @x { try { $_ ⚛= "zz"; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my num @x = 1e0, 2e0; for @x { try { $_ ⚛= 3e0; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 2][X::AdHoc X::AdHoc]',
    'my @*e; my num @x = 1e0, 2e0; for @x { try { $_ ⚛= 3e0; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my str @x = "a", "b"; for @x { try { $_ ⚛= "zz"; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[a b][X::AdHoc X::AdHoc]',
    'my @*e; my str @x = "a", "b"; for @x { try { $_ ⚛= "zz"; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my int @x = 1, 2; for @x { try { $_ ⚛= 2**70; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 2][X::AdHoc X::AdHoc]',
    'my @*e; my int @x = 1, 2; for @x { try { $_ ⚛= 2**70; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my int @x = 1, 2; for @x { $_ ⚛= 7 }; join("", (@x, @*e,).map(*.gist)) }, '[7 7][]',
    'my @*e; my int @x = 1, 2; for @x { $_ ⚛= 7 }';
is do { my @*e; my int @x = 1, 2; for @x { try { $_ ⚛= "7"; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[7 7][]',
    'my @*e; my int @x = 1, 2; for @x { try { $_ ⚛= "7"; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my int @x = 1, 2; for @x { $_⚛++ }; join("", (@x, @*e,).map(*.gist)) }, '[2 3][]',
    'my @*e; my int @x = 1, 2; for @x { $_⚛++ }';
is do { my @*e; my int @x = 1, 2; for @x { $_ ⚛+= 3 }; join("", (@x, @*e,).map(*.gist)) }, '[4 5][]',
    'my @*e; my int @x = 1, 2; for @x { $_ ⚛+= 3 }';
is do { my @*e; my uint8 @x = 1, 255; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 255][X::Multi::NoMatch X::Multi::NoMatch]',
    'my @*e; my uint8 @x = 1, 255; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my uint8 @x = 1, 255; for @x { try { $_ ⚛= 3; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 255][X::AdHoc X::AdHoc]',
    'my @*e; my uint8 @x = 1, 255; for @x { try { $_ ⚛= 3; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my uint8 @x = 1, 255; for @x { try { cas($_, { 5 }); CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 255][X::AdHoc X::AdHoc]',
    'my @*e; my uint8 @x = 1, 255; for @x { try { cas($_, { 5 }); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my uint8 @x = 1, 255; for @x { try { cas($_, 1, 5); CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 255][X::AdHoc X::AdHoc]',
    'my @*e; my uint8 @x = 1, 255; for @x { try { cas($_, 1, 5); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my uint8 @x = 1, 255; for @x { try { @*e.push: atomic-fetch($_); CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 255][X::AdHoc X::AdHoc]',
    'my @*e; my uint8 @x = 1, 255; for @x { try { @*e.push: atomic-fetch($_); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my int32 @x = 1, 2; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 2][X::AdHoc X::AdHoc]',
    'my @*e; my int32 @x = 1, 2; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my uint @x = 1, 2; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 2][X::Multi::NoMatch X::Multi::NoMatch]',
    'my @*e; my uint @x = 1, 2; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my int64 @x = 1, 2; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[2 3][]',
    'my @*e; my int64 @x = 1, 2; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my num @x = 1e0, 2e0; for @x { try { cas($_, { 5e0 }); CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 2][X::AdHoc X::AdHoc]',
    'my @*e; my num @x = 1e0, 2e0; for @x { try { cas($_, { 5e0 }); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my num @x = 1e0, 2e0; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[1 2][X::Multi::NoMatch X::Multi::NoMatch]',
    'my @*e; my num @x = 1e0, 2e0; for @x { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my str @x = "a", "b"; for @x { try { cas($_, { "5" }); CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[a b][X::AdHoc X::AdHoc]',
    'my @*e; my str @x = "a", "b"; for @x { try { cas($_, { "5" }); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my str @x = "a", "b"; for @x { try { @*e.push: atomic-fetch($_); CATCH { default { @*e.push: .^name } } } }; join("", (@x, @*e,).map(*.gist)) }, '[a b][X::AdHoc X::AdHoc]',
    'my @*e; my str @x = "a", "b"; for @x { try { @*e.push: atomic-fetch($_); CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my @n = [1,2], 3; for @n { try { $_ ⚛= 5; CATCH { default { @*e.push: .^name } } } }; join("", (@n, @*e,).map(*.gist)) }, '[5 5][]',
    'my @*e; my @n = [1,2], 3; for @n { try { $_ ⚛= 5; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my $n = [1,2]; try { $n⚛++; CATCH { default { @*e.push: .^name } } }; join("", ($n, @*e,).map(*.gist)) }, '[1 2][X::Multi::NoMatch]',
    'my @*e; my $n = [1,2]; try { $n⚛++; CATCH { default { @*e.push: .^name } } }';
is do { my @*e; my $n = [1,2]; given $n { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }; join("", ($n, @*e,).map(*.gist)) }, '[1 2][X::Multi::NoMatch]',
    'my @*e; my $n = [1,2]; given $n { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Int @n = 1, 3; for @n { try { $_ ⚛= Nil; CATCH { default { @*e.push: .^name } } } }; join("", (@n, @*e,).map(*.gist)) }, '[(Int) (Int)][]',
    'my @*e; my Int @n = 1, 3; for @n { try { $_ ⚛= Nil; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Int $n = 1; given $n { try { $_ ⚛= Nil; CATCH { default { @*e.push: .^name } } } }; join("", ($n, @*e,).map(*.gist)) }, '(Int)[]',
    'my @*e; my Int $n = 1; given $n { try { $_ ⚛= Nil; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Int $n = 1; given $n { $_ ⚛= Int }; join("", ($n, @*e,).map(*.gist)) }, '(Int)[]',
    'my @*e; my Int $n = 1; given $n { $_ ⚛= Int }';
is do { my @*e; subset Ev of Int where * %% 2; my Ev $n = 2; given $n { try { $_ ⚛= 3; CATCH { default { @*e.push: .^name } } } }; join("", ($n, @*e,).map(*.gist)) }, '2[X::TypeCheck::Assignment]',
    'my @*e; subset Ev of Int where * %% 2; my Ev $n = 2; given $n { try { $_ ⚛= 3; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Int() $n = 2; given $n { $_ ⚛= "3" }; join("", ($n.raku, @*e,).map(*.gist)) }, '"3"[]',
    'my @*e; my Int() $n = 2; given $n { $_ ⚛= "3" }';
is do { my @*e; my $n is default(4) = 2; given $n { $_ ⚛= Nil }; join("", ($n, @*e,).map(*.gist)) }, '4[]',
    'my @*e; my $n is default(4) = 2; given $n { $_ ⚛= Nil }';
is do { my @*e; my %h is Hash[Int]; %h<a> = 1; for %h.values { try { $_ ⚛= "x"; CATCH { default { @*e.push: .^name } } } }; join("", (%h, @*e,).map(*.gist)) }, '{a => 1}[X::TypeCheck::Assignment]',
    'my @*e; my %h is Hash[Int]; %h<a> = 1; for %h.values { try { $_ ⚛= "x"; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my Int %h = a=>1; for %h.values { try { $_ ⚛= "x"; CATCH { default { @*e.push: .^name } } } }; join("", (%h, @*e,).map(*.gist)) }, '{a => 1}[X::TypeCheck::Assignment]',
    'my @*e; my Int %h = a=>1; for %h.values { try { $_ ⚛= "x"; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my $n is default(4) = 2; given $n { $_ ⚛= Nil }; join("", ($n, @*e,).map(*.gist)) }, '4[]',
    'my @*e; my $n is default(4) = 2; given $n { $_ ⚛= Nil }';
is do { my @*e; my $n is default(4) = 2; for $n { cas($_, 2, Nil) }; join("", ($n, @*e,).map(*.gist)) }, '4[]',
    'my @*e; my $n is default(4) = 2; for $n { cas($_, 2, Nil) }';
is do { my @*e; my $n is default(4) = 2; $n ⚛= Nil; join("", ($n, @*e,).map(*.gist)) }, '4[]',
    'my @*e; my $n is default(4) = 2; $n ⚛= Nil';
is do { my @*e; my $n = 2; my \x = $n; x ⚛= [1,2]; join("", ($n, @*e,).map(*.gist)) }, '[1 2][]',
    'my @*e; my $n = 2; my x = $n; x ⚛= [1,2]';
is do { my @*e; my $n = 2; given $n { $_ ⚛= (1,2) }; join("", ($n.raku, @*e,).map(*.gist)) }, '$(1, 2)[]',
    'my @*e; my $n = 2; given $n { $_ ⚛= (1,2) }';
is do { my @*e; my atomicint $n = 2; given $n { $_⚛++ }; join("", ($n, @*e,).map(*.gist)) }, '3[]',
    'my @*e; my atomicint $n = 2; given $n { $_⚛++ }';
is do { my @*e; my atomicint $n = 2; given $n { $_ ⚛+= 4 }; join("", ($n, @*e,).map(*.gist)) }, '6[]',
    'my @*e; my atomicint $n = 2; given $n { $_ ⚛+= 4 }';
is do { my @*e; my atomicint $n = 2; for $n { cas($_, * + 3) }; join("", ($n, @*e,).map(*.gist)) }, '5[]',
    'my @*e; my atomicint $n = 2; for $n { cas($_, * + 3) }';
is do { my @*e; my atomicint $n = 2; for $n { $_ ⚛= "4" }; join("", ($n, @*e,).map(*.gist)) }, '4[]',
    'my @*e; my atomicint $n = 2; for $n { $_ ⚛= "4" }';
is do { my @*e; my atomicint $n = 2; await (^4).map: { start { $n⚛++ for ^10 } }; join("", ($n, @*e,).map(*.gist)) }, '42[]',
    'my @*e; my atomicint $n = 2; await (^4).map: { start { $n⚛++ for ^10 } }';
is do { my @*e; my atomicint @x = 1,2; for @x { $_⚛++; atomic-fetch-add($_, 5) }; join("", (@x, @*e,).map(*.gist)) }, '[7 8][]',
    'my @*e; my atomicint @x = 1,2; for @x { $_⚛++; atomic-fetch-add($_, 5) }';
is do { my @*e; my $n = 2; try { $n⚛++; CATCH { default { @*e.push: .^name } } }; join("", ($n, @*e,).map(*.gist)) }, '2[X::Multi::NoMatch]',
    'my @*e; my $n = 2; try { $n⚛++; CATCH { default { @*e.push: .^name } } }';
is do { my @*e; my Int $n = 2; given $n { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }; join("", ($n, @*e,).map(*.gist)) }, '2[X::Multi::NoMatch]',
    'my @*e; my Int $n = 2; given $n { try { $_⚛++; CATCH { default { @*e.push: .^name } } } }';
is do { my @*e; my $n = 5; my $r = do given $n { cas($_, { $_ + 1 }) }; join("", ($n, $r, @*e,).map(*.gist)) }, '66[]',
    'my @*e; my $n = 5; my $r = do given $n { cas($_, { $_ + 1 }) }';
is do { my @*e; my @a = 3,4; my @s = @a.map({ cas($_, 3, 10) }); join("", (@a, @s, @*e,).map(*.gist)) }, '[10 4][3 4][]',
    'my @*e; my @a = 3,4; my @s = @a.map({ cas($_, 3, 10) })';
