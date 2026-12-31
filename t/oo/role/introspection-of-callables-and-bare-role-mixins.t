use Test;

# What code objects, signatures and matches tell about themselves, and roles that
# need arguments mixed in without any.
# Each expected text is what Rakudo prints.

plan 20;

is do { (\(Mu) ~~ :($a), \(any(1, 2)) ~~ :($a), \(1, Mu) ~~ :($a, $b), \(Mu) ~~ :(Any $a)).join(' ') }, 'True True True False',
    '\\(Mu) ~~ :($a), \\(any(1, 2)) ~~ :($a), \\(1, Mu) ~~ :($a, $b), \\(Mu) ~~ :(Any $a)';
is do { my $s = (-> $a { }).signature; (\(Mu) ~~ $s, \(any(1, 2)) ~~ $s).join(' ') }, 'True True',
    '\\(Mu) ~~ $s, \\(any(1, 2)) ~~ $s';
is do { my sub f($a) { }; my sub g(Int $a) { }; my sub h(:$b) { }; (\(any(1, 2)) ~~ &f.signature, \(Mu) ~~ &f.signature, \(any(1, 2)) ~~ &g.signature, \(:b(any(1, 2))) ~~ &h.signature, \(:b(Mu)) ~~ &h.signature).join(' ') }, 'True False True True False',
    '\\(any(1, 2)) ~~ &f.signature, \\(Mu) ~~ &f.signature, \\(any(1, 2)) ~~ &g.signature, \\(:b(any(1, 2))) ~~ &h.signature, \\(:b(Mu)) ~~ &h.signature';
is do { my role R[::T] { }; my role Q[$x = 3] { method x { $x } }; ((5 but Q).x).join(' ') }, '3',
    '(5 but Q).x';
is do { my role R[$x] { }; (R[(1,2)].^name, R[[1,2]].^name).join(' ') }, 'R[List] R[Array]',
    'R[(1,2)].^name, R[[1,2]].^name';
is do { ((-> $x, $y? { }).cando(\(1)).elems, (sub ($a, $b?) { }).cando(\(1)).elems).join(' ') }, '1 1',
    '(-> $x, $y? { }).cando(\\(1)).elems, (sub ($a, $b?) { }).cando(\\(1)).elems';
is do { my $w = * + 1; ($w.ACCEPTS(1), 5 ~~ $w, $w.has-phasers, $w.has-loop-phasers).join(' ') }, '2 True False False',
    '$w.ACCEPTS(1), 5 ~~ $w, $w.has-phasers, $w.has-loop-phasers';
is do { my sub f() { }; (\(1) ~~ &f.signature, \() ~~ &f.signature).join(' ') }, 'False True',
    '\\(1) ~~ &f.signature, \\() ~~ &f.signature';
is do { my $w = * > 3; ($w.ACCEPTS(5), (1..6).grep($w)).join(' ') }, 'True 4 5 6',
    '$w.ACCEPTS(5), (1..6).grep($w)';
is do { my $w = * + 1; my $v = * + *; ($v.signature.raku, $w.signature.params[0].name).join(' ') }, ':(\\_whatever_arg_1, \\_whatever_arg_2) _whatever_arg_1',
    '$v.signature.raku, $w.signature.params[0].name';
is do { my $v = * + *; ($v.assuming(1).^name, $v.assuming(1)(2)).join(' ') }, 'Block 3',
    '$v.assuming(1).^name, $v.assuming(1)(2)';
is do { ((-> { NEXT now; 2 }).has-loop-phasers, (-> { LEAVE now; 2 }).has-loop-phasers, (-> { 2 }).has-loop-phasers).join(' ') }, 'True False False',
    '(-> { NEXT now; 2 }).has-loop-phasers, (-> { LEAVE now; 2 }).has-loop-phasers, (-> { 2 }).has-loop-phasers';
is do { ((-> & { 1 }).signature.raku, (-> &c:(Int) { }).signature.params[0].raku).join(' ') }, ':(&) &c:(Int $)',
    '(-> & { 1 }).signature.raku, (-> &c:(Int) { }).signature.params[0].raku';
is do { (\(1) ~~ :($a, $b?), \(1) ~~ :($a, $b), \("x") ~~ :(Int $a), \(1, :b) ~~ :($a, :$b), \(1, :c) ~~ :($a, :$b)).join(' ') }, 'True False False True False',
    '\\(1) ~~ :($a, $b?), \\(1) ~~ :($a, $b), \\("x") ~~ :(Int $a), \\(1, :b) ~~ :($a, :$b), \\(1, :c) ~~ :($a, :$b)';
is do { my $m = 'abc' ~~ /b/; ($m.invert.elems, $m[*-1].exception.message).join(' ') }, '0 Effective index out of range. Is: -1, should be in 0..^Inf',
    '$m.invert.elems, $m[*-1].exception.message';
throws-like { my role K[:$z!] { }; 5 but K }, X::Role::Parametric::NoSuchCandidate, 'my role K[:$z!] { }; 5 but K is refused';
throws-like { my role R[::T] { }; 5 but R }, X::Role::Parametric::NoSuchCandidate, 'my role R[::T] { }; 5 but R is refused';
throws-like { EVAL q[my role R[::T] { }; my class C does R { }; 1] }, X::Role::Parametric::NoSuchCandidate, 'EVAL q[my role R[::T] { }; my class C does R { }; 1] is refused';
throws-like { (-> $x { }).Capture }, X::Cannot::Capture, '(-> $x { }).Capture is refused';
throws-like { (sub f { }).Capture }, X::Cannot::Capture, '(sub f { }).Capture is refused';
