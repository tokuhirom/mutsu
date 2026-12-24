use Test;

# A class, a mixin or a closure that leaves its EVAL keeps the roles the EVAL declared (#23570).

plan 8;

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    EVAL q[my role Zq { }; 1]; R ::("Zq").^name; R EVAL(q[my role Zq { method a { 1 } }; Zq]).^name; my \r = EVAL q[my role Zr { method a { 1 } }; Zr]; R (5 but r).a;;
    is @said.join('|'), 'Failure|Zq|1',
        'EVAL q[my role Zq { }; 1]; say ::("Zq").^name; say EVAL(q[my role Zq { method a { 1 } }...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @r = (^3).map({ EVAL q[my role Rx { method n { "n" } }; my class Cx does Rx { }; Cx] }); R @r.map(*.new.n); R @r.map(*.^roles.elems); R @r[0] === @r[1];
    is @said.join('|'), '(n n n)|(1 1 1)|False',
        'my @r = (^3).map({ EVAL q[my role Rx { method n { "n" } }; my class Cx does Rx { }; Cx]...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    try EVAL q[my role Re { method n { 1 } }; my class Ce does Re { }; die "x"]; R EVAL q[my role Re { method n { 2 } }; my class Ce does Re { }; Ce.new.n]; my role Out { method o { "outer" } }; R EVAL q[my role Out { method o { "inner" } }; my class D does Out { }; D.new.o]; my class E does Out { }; R E.new.o;
    is @said.join('|'), '2|inner|outer',
        'try EVAL q[my role Re { method n { 1 } }; my class Ce does Re { }; die "x"]; say EVAL q...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    EVAL q[my role St { ... }; my role St { method s { 1 } }; my class Cs does St { }; R Cs.new.s]; R (EVAL q[my role G[::T] { method g { T.^name } }; my role G[::T, ::U] { method g { U.^name } }; class Cg does G[Int, Str] { }; Cg]).new.g;
    is @said.join('|'), '1|Str',
        'EVAL q[my role St { ... }; my role St { method s { 1 } }; my class Cs does St { }; say ...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @log; my \w = EVAL q[my role Ra { submethod BUILD { @log.push: "Ra" } }; my role Rb does Ra { submethod TWEAK { @log.push: "Rb" } }; my class Cb does Rb { }; Cb]; w.new; R @log; R w.^roles.map(*.^name); my $m = EVAL q[my role Mm { method hi { "hi" } }; my $x = "s" but Mm; $x]; R $m.hi; R $m ~~ Str;
    is @said.join('|'), '[Ra Rb]|(Rb Ra)|hi|True',
        'my @log; my w = EVAL q[my role Ra { submethod BUILD { @log.push: "Ra" } }; my role Rb d...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @log; my \w = EVAL q[my role R7 { submethod BUILD { @log.push: "R7" } }; my class C7 does R7 { }; C7]; w.new; R @log; R w.^roles; R w ~~ w.^roles[0]; R w.does(w.^roles[0]); R w.^roles[0].^name; R w.new.^roles.elems;
    is @said.join('|'), '[R7]|((R7))|True|True|R7|1',
        'my @log; my w = EVAL q[my role R7 { submethod BUILD { @log.push: "R7" } }; my class C7 ...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my @log; sub mk($n) { EVAL "my role R8 \{ submethod TWEAK \{ @log.push: \x27$n\x27 \} \}; my class C8 does R8 \{ \}; C8" }; my @c = mk(1), mk(2); .new for @c; R @log; R @c[0].^roles[0] === @c[1].^roles[0];
    is @said.join('|'), '[1 2]|False',
        'my @log; sub mk($n) { EVAL "my role R8 { submethod TWEAK { @log.push: x27$nx27 } }; my ...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my $f = EVAL q[my role Q { has $.v = 4; submethod TWEAK { $!v = 9 } }; sub { my class I does Q { }; I.new }]; R $f().v; R $f().^roles; my \w = EVAL q[my role T[::X] { method t { X.^name } }; my class U does T[Int] { }; U]; R w.new.t; R w.^roles;
    is @said.join('|'), '9|((Q))|Int|((T[Int]))',
        'my $f = EVAL q[my role Q { has $.v = 4; submethod TWEAK { $!v = 9 } }; sub { my class I...';
}
