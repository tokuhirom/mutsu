use Test;

plan 84;

# An element that does not exist yet, collected by a loop or listed by an argument, reads as undefined everywhere.

is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ((do for <x y> { %h{$_} })>>.defined).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ((do for <x y> { %h{$_} }) >>~>> "a").gist }, '(1a a)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ((do for <x y> { %h{$_} }) >>+>> 1).gist }, '(2 1)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ("a" <<~<< (do for <x y> { %h{$_} })).gist }, '(a1 a)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; join("", (sprintf("%s-%s", |(do for <x y> { %h{$_} })),).map(*.gist)) }, '1-',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; join("", (sprintf("%s-%s", (do for <x y> { %h{$_} })),).map(*.gist)) }, '1-',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (%((do for <x y> { %h{$_} }))).gist }, '{1 => (Any)}',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).hash).gist }, '{1 => (Any)}',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ((<a b> Z (do for <x y> { %h{$_} }))>>.Str).gist }, '((a 1) (b ))',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ((<a b> Z (do for <x y> { %h{$_} })).map(*.join)).gist }, '(a1 b)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ((<a b> Z (do for <x y> { %h{$_} })).flat.map(*.defined)).gist }, '(True True True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ((<a b> X (do for <x y> { %h{$_} })).map(*.join)).gist }, '(a1 a b1 b)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).sum).gist }, '1',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ([+] (do for <x y> { %h{$_} })).gist }, '1',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).Set.keys.map(*.defined).sort).gist }, '(False True)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).pairs.map(*.value.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).kv.map(*.defined)).gist }, '(True True True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).map(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).map({ $_ ~ "a" })).gist }, '(1a a)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).grep(*.defined)).gist }, '(1)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).fmt("%s")).gist }, '1 ',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).join("|")).gist }, '1|',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).antipairs.map(*.key.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).rotor(2).map(*[1].defined)).gist }, '(False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).sort(*.defined).map(*.defined)).gist }, '(False True)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).tail.defined).gist }, 'False',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).reverse.map(*.defined)).gist }, '(False True)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).unique.map(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).combinations(1).map(*[0].defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; join("", (((do for <x y> { %h{$_} })).reduce({ ($^a.defined, $^b.defined) }),).map(*.gist)) }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (-«(do for <x y> { %h{$_} })).gist }, '(-1 0)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} }))>>.Str).gist }, '(1 )',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} }))».so).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })) »//» 5).gist }, '(1 5)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).any.defined).gist }, 'True',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).minmax).gist }, '1..1',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).max).gist }, '1',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).Array).gist }, '[1 (Any)]',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ([(do for <x y> { %h{$_} })]).gist }, '[1 (Any)]',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).List).gist }, '(1 (Any))',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).Str).gist }, '1 ',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).gist).gist }, '(1 (Any))',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).first(!*.defined).defined).gist }, 'False',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ({ a => ((do for <x y> { %h{$_} }))[1] }).gist }, '{a => (Any)}',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} }))[1].defined).gist }, 'False',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} }))[1] // 7).gist }, '7',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).batch(1).map(*[0].defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).permutations[0].map(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).rotate.map(*.defined)).gist }, '(False True)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} }))>>.VAR.map(*.^name)).gist }, '(Scalar Scalar)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).Seq.map(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).cache.map(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).item.map(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; join("", (((do for <x y> { %h{$_} }), 1).flat.map(*.defined),).map(*.gist)) }, '(True False True)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).deepmap(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).duckmap(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).nodemap(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).iterator.pull-one).gist }, '1',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; join("", (((do for <x y> { %h{$_} })) eqv (1, Any),).map(*.gist)) }, 'True',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).pairup).gist }, '(1 => (Any))',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).tree(*.map(*.defined))).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).toggle(*.defined)).gist }, '(1)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })) (|) (3,)).gist }, 'Set((Any) 1 3)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).categorize(*.defined).keys.sort).gist }, '(False True)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} }))>>.&{ .defined }).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).Slip.map(*.defined)).gist }, '(True False)',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })).elems).gist }, '2',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ("{(do for <x y> { %h{$_} })}").gist }, '1 ',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; ("@((do for <x y> { %h{$_} }))[]").gist }, '1 ',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })) ~ "z").gist }, '1 z',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })) x 2).gist }, '1 1 ',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h = x => 1; (((do for <x y> { %h{$_} })) xx 2).gist }, '((1 (Any)) (1 (Any)))',
    'CONTROL { when CX::Warn { .resume } }; my %h = x => 1';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r[0]++; @r }; join("", (f(do for 1..3 { %h<zz> }), %h,).map(*.gist)) }, '[1 (Any) (Any)]{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r[0]++; @r }; join("", (f((%h<zz>, %h<y>)), %h,).map(*.gist)) }, '[1 (Any)]{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r[0]++; @r }; join("", (f(%h<zz>, %h<y>), %h,).map(*.gist)) }, '[1 (Any)]{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(+@r) { @r[0]++; @r }; join("", (f((%h<zz>, %h<y>)), %h,).map(*.gist)) }, '[1 (Any)]{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(+@r) { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(**@r) { @r[0]++; @r }; join("", (f(%h<zz>, %h<y>), %h,).map(*.gist)) }, '[1 (Any)]{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(**@r) { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r[0]++; @r }; join("", (f(|(%h<zz>, %h<y>)), %h,).map(*.gist)) }, '[1 (Any)]{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my $a; my $b; sub f(*@r) { @r[0]++; @r }; join("", (f(($a, $b)), $a,).map(*.gist)) }, '[1 (Any)](Any)',
    'CONTROL { when CX::Warn { .resume } }; my $a; my $b; sub f(*@r) { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my $a; my $b; sub f(*@r) { @r[0]++; @r }; join("", (f(|($a, $b)), $a,).map(*.gist)) }, '[1 (Any)](Any)',
    'CONTROL { when CX::Warn { .resume } }; my $a; my $b; sub f(*@r) { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my $o = class { method f(*@r) { @r[0]++; @r } }.new; join("", ($o.f((%h<zz>, %h<y>)), %h,).map(*.gist)) }, '[1 (Any)]{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my $o = class { method f(*@r) { @r[0]++; @r } }.new';
is do { CONTROL { when CX::Warn { .resume } }; my %h; my &f = -> *@r { @r[0]++; @r }; join("", (f((%h<zz>, %h<y>)), %h,).map(*.gist)) }, '[1 (Any)]{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; my &f = -> *@r { @r[0]++; @r }';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r.elems }; join("", (f(|(%h<zz>, %h<y>)), %h,).map(*.gist)) }, '2{}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r) { @r.elems }';
is do { CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r is raw) { @r[0] = 5; @r }; join("", (f((%h<zz>, %h<y>)), %h,).map(*.gist)) }, '(5 (Any)){zz => 5}',
    'CONTROL { when CX::Warn { .resume } }; my %h; sub f(*@r is raw) { @r[0] = 5; @r }';
