use Test;

# A routine hands one of its own variables to a call that writes through it:
# the variable itself is what the callee gets, with and without parameters of
# the routine's own, and on each of several calls (#23855).

plan 103;

sub three(&code) { my @got; for ^3 { my $got = code(1); @got.push($got) }; @got }
sub raw2($x is raw, $v, *@) { $x = $v }
sub rw1($x is rw) { $x++ }
sub rw2($x is rw, *@r) { $x++ }
sub setto($x is rw, $v, *@) { $x = $v }
multi mm(Int $x is rw) { $x += 10 }
multi mm(Str $x) { 'str' }
sub fwd(|c) { rw1(|c) }
sub named(:$x! is rw) { $x++ }
sub nraw(:$x is raw) { $x++ }
sub sl(\x) { x = 5 }
sub arr(@a) { @a.push(1) }
sub name-raw(\x, *@) { x.VAR.name }
sub name-capture(|c) { c[0].VAR.name }
sub name-slurpy(*@a is raw) { @a[0].VAR.name }
sub both(*@a is raw) { @a[0]++; @a[1]++ }
sub swapem($a is rw, $b is rw) { ($a, $b) = ($b, $a) }
sub give-back($x is rw) is rw { $x }

sub a01($q) { my $s = "hello"; my $r := substr-rw($s, 0, 1); $r = "J"; $s }
{
    sub a01n() { my $s = "hello"; my $r := substr-rw($s, 0, 1); $r = "J"; $s }
    is three(&a01).map({ ~$_ }).join(' '), 'Jello Jello Jello', q[substr-rw bind];
    my @got; @got.push(a01n()) for ^3;
    is @got.join(' '), 'Jello Jello Jello', q[substr-rw bind, no parameters];
}

sub a02($q) { my $s = "hello"; substr-rw($s, 0, 1) = "J"; $s }
{
    sub a02n() { my $s = "hello"; substr-rw($s, 0, 1) = "J"; $s }
    is three(&a02).map({ ~$_ }).join(' '), 'Jello Jello Jello', q[substr-rw =];
    my @got; @got.push(a02n()) for ^3;
    is @got.join(' '), 'Jello Jello Jello', q[substr-rw =, no parameters];
}

sub a03($q) { my $s = "hello"; $s.substr-rw(0, 1) = "J"; $s }
{
    sub a03n() { my $s = "hello"; $s.substr-rw(0, 1) = "J"; $s }
    is three(&a03).map({ ~$_ }).join(' '), 'Jello Jello Jello', q[.substr-rw =];
    my @got; @got.push(a03n()) for ^3;
    is @got.join(' '), 'Jello Jello Jello', q[.substr-rw =, no parameters];
}

sub a04($q) { my $s = "hello"; my $r := $s.substr-rw(0, 1); $r = 'J'; $s }
{
    sub a04n() { my $s = "hello"; my $r := $s.substr-rw(0, 1); $r = 'J'; $s }
    is three(&a04).map({ ~$_ }).join(' '), 'Jello Jello Jello', q[.substr-rw bind];
    my @got; @got.push(a04n()) for ^3;
    is @got.join(' '), 'Jello Jello Jello', q[.substr-rw bind, no parameters];
}

sub a05($q) { my $s = 1; raw2($s, 3); $s }
{
    sub a05n() { my $s = 1; raw2($s, 3); $s }
    is three(&a05).map({ ~$_ }).join(' '), '3 3 3', q[raw2];
    my @got; @got.push(a05n()) for ^3;
    is @got.join(' '), '3 3 3', q[raw2, no parameters];
}

sub a06($q) { my $s = 1; rw1($s); $s }
{
    sub a06n() { my $s = 1; rw1($s); $s }
    is three(&a06).map({ ~$_ }).join(' '), '2 2 2', q[rw1];
    my @got; @got.push(a06n()) for ^3;
    is @got.join(' '), '2 2 2', q[rw1, no parameters];
}

sub a07($q) { my $s = 1; rw2($s); $s }
{
    sub a07n() { my $s = 1; rw2($s); $s }
    is three(&a07).map({ ~$_ }).join(' '), '2 2 2', q[rw2];
    my @got; @got.push(a07n()) for ^3;
    is @got.join(' '), '2 2 2', q[rw2, no parameters];
}

sub a08($q) { my $s = 1; setto($s, 4); $s }
{
    sub a08n() { my $s = 1; setto($s, 4); $s }
    is three(&a08).map({ ~$_ }).join(' '), '4 4 4', q[setto];
    my @got; @got.push(a08n()) for ^3;
    is @got.join(' '), '4 4 4', q[setto, no parameters];
}

sub a09($q) { my $s = 1; mm($s); $s }
{
    sub a09n() { my $s = 1; mm($s); $s }
    is three(&a09).map({ ~$_ }).join(' '), '11 11 11', q[multi rw];
    my @got; @got.push(a09n()) for ^3;
    is @got.join(' '), '11 11 11', q[multi rw, no parameters];
}

sub a10($q) { my $s = 1; fwd($s); $s }
{
    sub a10n() { my $s = 1; fwd($s); $s }
    is three(&a10).map({ ~$_ }).join(' '), '2 2 2', q[capture fwd];
    my @got; @got.push(a10n()) for ^3;
    is @got.join(' '), '2 2 2', q[capture fwd, no parameters];
}

sub a11($q) { my $s = 1; named(x => $s); $s }
{
    sub a11n() { my $s = 1; named(x => $s); $s }
    is three(&a11).map({ ~$_ }).join(' '), '2 2 2', q[named rw];
    my @got; @got.push(a11n()) for ^3;
    is @got.join(' '), '2 2 2', q[named rw, no parameters];
}

sub a12($q) { my $s = 1; named(:x($s)); $s }
{
    sub a12n() { my $s = 1; named(:x($s)); $s }
    is three(&a12).map({ ~$_ }).join(' '), '2 2 2', q[:x($s) rw];
    my @got; @got.push(a12n()) for ^3;
    is @got.join(' '), '2 2 2', q[:x($s) rw, no parameters];
}

sub a13($q) { my $s = 1; nraw(x => $s); $s }
{
    sub a13n() { my $s = 1; nraw(x => $s); $s }
    is three(&a13).map({ ~$_ }).join(' '), '2 2 2', q[named raw];
    my @got; @got.push(a13n()) for ^3;
    is @got.join(' '), '2 2 2', q[named raw, no parameters];
}

sub a14($q) { my $s = 1; sl($s); $s }
{
    sub a14n() { my $s = 1; sl($s); $s }
    is three(&a14).map({ ~$_ }).join(' '), '5 5 5', q[sigilless];
    my @got; @got.push(a14n()) for ^3;
    is @got.join(' '), '5 5 5', q[sigilless, no parameters];
}

sub a15($q) { my $s = 3; undefine($s) = 4; $s }
{
    sub a15n() { my $s = 3; undefine($s) = 4; $s }
    is three(&a15).map({ ~$_ }).join(' '), '4 4 4', q[undefine =];
    my @got; @got.push(a15n()) for ^3;
    is @got.join(' '), '4 4 4', q[undefine =, no parameters];
}

sub a17($q) { my $s = 'ab'; chomp($s); my $b = Buf.new(1,2); my $r := subbuf-rw($b, 0, 1); $r = Buf.new(7); $b.list.join(',') }
{
    sub a17n() { my $s = 'ab'; chomp($s); my $b = Buf.new(1,2); my $r := subbuf-rw($b, 0, 1); $r = Buf.new(7); $b.list.join(',') }
    is three(&a17).map({ ~$_ }).join(' '), '7,2 7,2 7,2', q[subbuf-rw bind];
    my @got; @got.push(a17n()) for ^3;
    is @got.join(' '), '7,2 7,2 7,2', q[subbuf-rw bind, no parameters];
}

sub a18($q) { my %f is SetHash }
{
    sub a18n() { my %f is SetHash }
    is three(&a18).map({ .^name }).join(' '), 'SetHash SetHash SetHash', q[tail is SetHash];
    my @got; @got.push(a18n().^name) for ^3;
    is @got.join(' '), 'SetHash SetHash SetHash', q[tail is SetHash, no parameters];
}

sub a19($q) { my %f is SetHash; %f<a> = True; %f.^name }
{
    sub a19n() { my %f is SetHash; %f<a> = True; %f.^name }
    is three(&a19).map({ ~$_ }).join(' '), 'SetHash SetHash SetHash', q[is SetHash];
    my @got; @got.push(a19n()) for ^3;
    is @got.join(' '), 'SetHash SetHash SetHash', q[is SetHash, no parameters];
}

sub a20($q) { my @f is default(3); @f[2] }
{
    sub a20n() { my @f is default(3); @f[2] }
    is three(&a20).map({ ~$_ }).join(' '), '3 3 3', q[is default];
    my @got; @got.push(a20n()) for ^3;
    is @got.join(' '), '3 3 3', q[is default, no parameters];
}

sub a21($q) { my $s = 1; my $r := $s; $r = 2; $s }
{
    sub a21n() { my $s = 1; my $r := $s; $r = 2; $s }
    is three(&a21).map({ ~$_ }).join(' '), '2 2 2', q[bind var];
    my @got; @got.push(a21n()) for ^3;
    is @got.join(' '), '2 2 2', q[bind var, no parameters];
}

sub a22($q) { my $s = 1; my &f = &rw1; f($s); $s }
{
    sub a22n() { my $s = 1; my &f = &rw1; f($s); $s }
    is three(&a22).map({ ~$_ }).join(' '), '2 2 2', q[code var];
    my @got; @got.push(a22n()) for ^3;
    is @got.join(' '), '2 2 2', q[code var, no parameters];
}

sub a23($q) { my $s = 1; &rw1($s); $s }
{
    sub a23n() { my $s = 1; &rw1($s); $s }
    is three(&a23).map({ ~$_ }).join(' '), '2 2 2', q[&rw1()];
    my @got; @got.push(a23n()) for ^3;
    is @got.join(' '), '2 2 2', q[&rw1(), no parameters];
}

sub a24($q) { my @a = 1, 2; rw1(@a[0]); @a[0] }
{
    sub a24n() { my @a = 1, 2; rw1(@a[0]); @a[0] }
    is three(&a24).map({ ~$_ }).join(' '), '2 2 2', q[element rw];
    my @got; @got.push(a24n()) for ^3;
    is @got.join(' '), '2 2 2', q[element rw, no parameters];
}

sub a25($q) { my %h = a => 1; rw1(%h<a>); %h<a> }
{
    sub a25n() { my %h = a => 1; rw1(%h<a>); %h<a> }
    is three(&a25).map({ ~$_ }).join(' '), '2 2 2', q[hash element rw];
    my @got; @got.push(a25n()) for ^3;
    is @got.join(' '), '2 2 2', q[hash element rw, no parameters];
}

sub a26($q) { my @a; arr(@a); arr(@a); @a.elems }
{
    sub a26n() { my @a; arr(@a); arr(@a); @a.elems }
    is three(&a26).map({ ~$_ }).join(' '), '2 2 2', q[array];
    my @got; @got.push(a26n()) for ^3;
    is @got.join(' '), '2 2 2', q[array, no parameters];
}

sub a27($q) { my $s = 1; rw1 $s if $s; rw1($s) for ^2; $s }
{
    sub a27n() { my $s = 1; rw1 $s if $s; rw1($s) for ^2; $s }
    is three(&a27).map({ ~$_ }).join(' '), '4 4 4', q[in loop];
    my @got; @got.push(a27n()) for ^3;
    is @got.join(' '), '4 4 4', q[in loop, no parameters];
}

sub a28($q) { my $s = 1; my @l = $s, 2; $_++ for $s; $s }
{
    sub a28n() { my $s = 1; my @l = $s, 2; $_++ for $s; $s }
    is three(&a28).map({ ~$_ }).join(' '), '2 2 2', q[for topic];
    my @got; @got.push(a28n()) for ^3;
    is @got.join(' '), '2 2 2', q[for topic, no parameters];
}

sub a29($q) { my $s = 1; $_ = 9 given $s; $s }
{
    sub a29n() { my $s = 1; $_ = 9 given $s; $s }
    is three(&a29).map({ ~$_ }).join(' '), '9 9 9', q[given];
    my @got; @got.push(a29n()) for ^3;
    is @got.join(' '), '9 9 9', q[given, no parameters];
}

sub a30($q) { my $s = 1; ($s, my $z) = 5, 6; $s + $z }
{
    sub a30n() { my $s = 1; ($s, my $z) = 5, 6; $s + $z }
    is three(&a30).map({ ~$_ }).join(' '), '11 11 11', q[list assign];
    my @got; @got.push(a30n()) for ^3;
    is @got.join(' '), '11 11 11', q[list assign, no parameters];
}

sub a31($q) { my $s = 1; my $p = (k => $s); $p.value = 4; $s }
{
    sub a31n() { my $s = 1; my $p = (k => $s); $p.value = 4; $s }
    is three(&a31).map({ ~$_ }).join(' '), '4 4 4', q[pair value];
    my @got; @got.push(a31n()) for ^3;
    is @got.join(' '), '4 4 4', q[pair value, no parameters];
}

sub a32($q) { my $s = 1; my $c = \($s); rw1(|$c); $s }
{
    sub a32n() { my $s = 1; my $c = \($s); rw1(|$c); $s }
    is three(&a32).map({ ~$_ }).join(' '), '2 2 2', q[capture literal];
    my @got; @got.push(a32n()) for ^3;
    is @got.join(' '), '2 2 2', q[capture literal, no parameters];
}

sub a33($q) { my $s = 1; my @b := [$s, 2]; @b[0] = 8; $s }
{
    sub a33n() { my $s = 1; my @b := [$s, 2]; @b[0] = 8; $s }
    is three(&a33).map({ ~$_ }).join(' '), '1 1 1', q[array composer];
    my @got; @got.push(a33n()) for ^3;
    is @got.join(' '), '1 1 1', q[array composer, no parameters];
}

sub a34($q) { my $s = 'abc'; $s ~~ s/b/x/; $s }
{
    sub a34n() { my $s = 'abc'; $s ~~ s/b/x/; $s }
    is three(&a34).map({ ~$_ }).join(' '), 'axc axc axc', q[s///];
    my @got; @got.push(a34n()) for ^3;
    is @got.join(' '), 'axc axc axc', q[s///, no parameters];
}

sub a35($q) { my $s = 1; cas($s, 1, 7); $s }
{
    sub a35n() { my $s = 1; cas($s, 1, 7); $s }
    is three(&a35).map({ ~$_ }).join(' '), '7 7 7', q[cas];
    my @got; @got.push(a35n()) for ^3;
    is @got.join(' '), '7 7 7', q[cas, no parameters];
}

sub a36($q) { my $s = 1; my $x = ($s = 4) + $s; $x }
{
    sub a36n() { my $s = 1; my $x = ($s = 4) + $s; $x }
    is three(&a36).map({ ~$_ }).join(' '), '8 8 8', q[assign expr];
    my @got; @got.push(a36n()) for ^3;
    is @got.join(' '), '8 8 8', q[assign expr, no parameters];
}

sub a37($q) { my $s = 1; (rw1($s), $s).join('-') }
{
    sub a37n() { my $s = 1; (rw1($s), $s).join('-') }
    is three(&a37).map({ ~$_ }).join(' '), '1-2 1-2 1-2', q[order];
    my @got; @got.push(a37n()) for ^3;
    is @got.join(' '), '1-2 1-2 1-2', q[order, no parameters];
}

sub a38($q) { my $s = 1; swapem($s, my $o = 2); $s }
{
    sub a38n() { my $s = 1; swapem($s, my $o = 2); $s }
    is three(&a38).map({ ~$_ }).join(' '), '2 2 2', q[swap];
    my @got; @got.push(a38n()) for ^3;
    is @got.join(' '), '2 2 2', q[swap, no parameters];
}

sub b1($q) { my $b = 1; name-raw($b) }
{
    sub b1n() { my $b = 1; name-raw($b) }
    is three(&b1).map({ ~$_ }).join(' '), '$b $b $b', q[name of a sigilless argument];
    my @got; @got.push(b1n()) for ^3;
    is @got.join(' '), '$b $b $b', q[name of a sigilless argument, no parameters];
}

sub b2($q) { my $b = 1; name-capture($b) }
{
    sub b2n() { my $b = 1; name-capture($b) }
    is three(&b2).map({ ~$_ }).join(' '), '$b $b $b', q[name of a capture element];
    my @got; @got.push(b2n()) for ^3;
    is @got.join(' '), '$b $b $b', q[name of a capture element, no parameters];
}

sub b3($q) { my $b = 1; name-slurpy($b) }
{
    sub b3n() { my $b = 1; name-slurpy($b) }
    is three(&b3).map({ ~$_ }).join(' '), '$b $b $b', q[name of a raw slurpy element];
    my @got; @got.push(b3n()) for ^3;
    is @got.join(' '), '$b $b $b', q[name of a raw slurpy element, no parameters];
}

sub b4($q) { my $b = 1; my $c = 10; both($b, $c); "$b $c" }
{
    sub b4n() { my $b = 1; my $c = 10; both($b, $c); "$b $c" }
    is (^3).map({ b4(1) }).join(' '), '2 11 2 11 2 11', q[raw slurpy elements];
    is (^3).map({ b4n() }).join(' '), '2 11 2 11 2 11', q[raw slurpy elements, no parameters];
}

sub b5($q) { my $b = 1; my $c := give-back($b); $c = 6; $b }
{
    sub b5n() { my $b = 1; my $c := give-back($b); $c = 6; $b }
    is three(&b5).map({ ~$_ }).join(' '), '6 6 6', q[a bind to what an `is rw` sub returns];
    my @got; @got.push(b5n()) for ^3;
    is @got.join(' '), '6 6 6', q[a bind to what an `is rw` sub returns, no parameters];
}

sub b6($q) { my $b = 1; give-back($b) = 8; $b }
{
    sub b6n() { my $b = 1; give-back($b) = 8; $b }
    is three(&b6).map({ ~$_ }).join(' '), '8 8 8', q[an assignment to what an `is rw` sub returns];
    my @got; @got.push(b6n()) for ^3;
    is @got.join(' '), '8 8 8', q[an assignment to what an `is rw` sub returns, no parameters];
}

# One variable passed twice is one container.
sub raw-twice($a is raw, $b is raw) { $a = 2; $b.defined }
sub rw-twice($a is rw, $b is rw) { $a = 2; $b }
sub term-twice(\a, \b) { a = 2; b }
sub capture-twice(|c) { c[0] = 2; c[1] }
sub raw-then-value($a is raw, $b) { $a = 2; $b }
sub same($a is rw, $b is rw) { $a =:= $b }
sub native-twice(int $a is rw, int $b is rw) { $a = 7; $b }
sub twice-in-a-sub() {
    my sub f { my $s = 1; raw-twice($s, $s); $s }; f()
}
sub twice-with-a-parameter($q) {
    my $s = 1; raw-twice($s, $s); $s
}
is twice-in-a-sub(), 2, 'is raw twice, in a nested sub';
is twice-with-a-parameter(1), 2, 'is raw twice';
sub twice($k) {
    my $s = 1;
    my int $i = 1;
    my $r = do given $k {
        when 'rw' { rw-twice($s, $s) }
        when 'term' { term-twice($s, $s) }
        when 'capture' { capture-twice($s, $s) }
        when 'value' { raw-then-value($s, $s) }
        when 'native' { native-twice($i, $i) }
    }
    "$r $s $i"
}
is twice('rw'), '2 2 1', 'is rw twice';
is twice('term'), '2 2 1', 'two terms';
is twice('capture'), '2 2 1', 'a capture of one variable twice';
is twice('value'), '1 2 1', 'raw, then a value';
is twice('native'), '7 1 7', 'a native variable twice';
sub rw-twice-flat($q) { my $s = 1; my $r = rw-twice($s, $s); "$r $s" }
sub term-twice-flat($q) { my $s = 1; my $r = term-twice($s, $s); "$r $s" }
sub capture-twice-flat($q) { my $s = 1; my $r = capture-twice($s, $s); "$r $s" }
sub native-twice-flat($q) { my int $s = 1; my $r = native-twice($s, $s); "$r $s" }
sub same-flat($q) { my $s = 1; my $t = 1; same($s, $s) ~ same($s, $t) }
is rw-twice-flat(1), '2 2', 'is rw twice, without a given';
is term-twice-flat(1), '2 2', 'two terms, without a given';
is capture-twice-flat(1), '2 2', 'a capture, without a given';
is native-twice-flat(1), '7 7', 'native, without a given';
is same-flat(1), 'TrueFalse', '=:=';

# A native variable has no Scalar for a raw parameter to bind.
sub set-raw($x is raw) { $x = 3 }
sub set-term(\x) { x = 3 }
sub set-rw($x is rw) { $x = 3 }
sub set-capture(|c) { c[0] = 3 }
sub native-raw($q) { my int $s = 2; set-raw($s); $s }
sub native-num($q) { my num $s = 2e0; set-raw($s); $s }
sub native-term($q) { my int $s = 2; set-term($s); $s }
sub native-rw($q) { my int $s = 2; set-rw($s); $s }
sub native-capture($q) { my int $s = 2; set-capture($s); $s }
dies-ok { native-raw(1) }, 'int to is raw';
dies-ok { native-num(1) }, 'num to is raw';
dies-ok { native-term(1) }, 'int to a term';
is native-rw(1), 3, 'int to is rw';
is native-capture(1), 3, 'int to a capture';
