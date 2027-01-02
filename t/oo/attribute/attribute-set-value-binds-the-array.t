use MONKEY;
use Test;
# `Attribute.set_value` binds an array as its own container, and `clone` keeps its element type (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢use nqp; my class R { }; my class B { has R @.rows; has @.q; has $.s }; my $o := nqp::create(B); my $a = B.^attributes[0]; $a.set_value($o, Array[R].new); say $o.rows.^name; say $o.clone(rows => [R.new]).rows.^name; say $o.clone(q => [1]).rows.^name｣,
    Q｢use nqp; my class R { }; my class B { has R @.rows; }; my $o := nqp::create(B); say $o.clone(rows => [R.new]).rows.^name; my $p := nqp::create(B); say $p.rows.^name; say $p.clone(rows => [R.new]).rows.^name｣,
    Q｢use nqp; my class B { has Int %.rows; }; my $o = B.new; B.^attributes[0].set_value($o, Hash[Int].new); say $o.clone(rows => {a => 1}).rows.^name｣,
    Q｢use nqp; my class R { }; my class B { has R @.rows; }; sub sn(Mu \v) { my \copy = nqp::what(v).new; return copy }; sub mk(Mu \val) { my \c = nqp::create(B); for B.^attributes -> $attr { my \cur = $attr.get_value(val); my \child = sn(cur); $attr.set_value(c, child) }; c }; my $o = mk(B.new); say $o.rows.^name; say $o.clone(rows => [R.new]).rows.^name; say mk($o.clone(rows => [R.new])).rows.^name｣,
    Q｢use nqp; my class R { }; my class B { has R @.rows; }; my \ch = Array[R].new; my $o = B.new; B.^attributes[0].set_value($o, ch); say $o.clone(rows => [R.new]).rows.^name; my \ch2 := Array[R].new; B.^attributes[0].set_value($o, ch2); say $o.clone(rows => [R.new]).rows.^name｣,
    Q｢use nqp; my class R { }; my class B { has R @.rows; }; my \c = nqp::create(B); my $a = B.^attributes[0]; my \t = $a.get_value(c); say nqp::iscont(t); say t.VAR.^name; my $o := c; say nqp::iscont($a.get_value($o))｣,
    Q｢use nqp; my class R { }; my class B { has R @.rows; }; my $o = B.new; my $a = B.^attributes[0]; say nqp::iscont($a.get_value($o)); my $q = $o.clone(rows => [R.new]); say nqp::iscont($a.get_value($q)); say nqp::what($a.get_value($q)).^name; $a.set_value($o, $o.rows); say nqp::iscont($a.get_value($o)); my \z = $o.rows; $a.set_value($o, z); say nqp::iscont($a.get_value($o)); $q = $o.clone(rows => [R.new]); say nqp::iscont($a.get_value($q)); say nqp::what($a.get_value($q)).^name｣,
    Q｢use nqp; my class R { }; my class B { has R @.rows; }; my $o = B.new; my $a = B.^attributes[0]; sub f(Mu \a) { my \ch = a; $a.set_value($o, ch) }; f($o.rows); say nqp::iscont($a.get_value($o)); f(Array[R].new); say nqp::iscont($a.get_value($o)); my $q = $o.clone(rows => [R.new]); say nqp::what($a.get_value($q)).^name｣,
    Q｢use nqp; my class R { }; my class B { has R @.rows; }; my $o = B.new; my $a = B.^attributes[0]; sub g(Mu \v) { my $r = 0; { LEAVE $r = 1; my \copy = nqp::what(v).new; copy[0] = R.new; return copy } }; sub f(Mu \a) { my \ch = g(a); if ch ~~ Positional { $a.set_value($o, ch) } }; f($o.rows); say nqp::iscont($a.get_value($o)); my $q = $o.clone(rows => [R.new]); say nqp::what($a.get_value($q)).^name｣,
    Q｢use nqp; my class B { has @.rows; }; my $o = B.new; my $a = B.^attributes[0]; sub f(\a) { my \ch = a; $a.set_value($o, ch) }; f([1]); say nqp::iscont($a.get_value($o)), $a.get_value($o).raku｣,
    Q｢use nqp; my class B { has @.rows; }; my $o = B.new; my $a = B.^attributes[0]; sub f(\a) { my \ch = a; $a.set_value($o, ch) }; my @z = 1; f(@z); say nqp::iscont($a.get_value($o)), $a.get_value($o).raku｣,
    Q｢use nqp; my class B { has @.rows; }; my $o = B.new; my $a = B.^attributes[0]; sub f(\a) { my \ch = a; $a.set_value($o, ch); say nqp::iscont(ch) }; my @z = 1; f(@z); say nqp::iscont($a.get_value($o)), $a.get_value($o).raku｣,
    Q｢use nqp; my class B { has @.rows; }; my $o = B.new; my $a = B.^attributes[0]; sub f(\a) { my \ch = a; $a.set_value($o, ch) }; f([1]); my \v = $a.get_value($o); say nqp::iscont(v), v.VAR.^name, v.raku; my $q := $a.get_value($o); say nqp::iscont($q), $q.VAR.^name; say nqp::iscont($o.rows); say nqp::iscont(nqp::getattr($o, B, '@!rows'))｣,
);
my @expected = (
    "Array[R]\nArray[R]\nArray[R]\n",
    "Array[R]\nArray[R]\nArray[R]\n",
    "Hash[Int]\n",
    "Array[R]\nArray[R]\nArray[R]\n",
    "Array[R]\nArray[R]\n",
    "0\nArray[R]\n0\n",
    "0\n0\nArray[R]\n0\n0\n0\nArray[R]\n",
    "0\n0\nArray[R]\n",
    "0\nArray[R]\n",
    "0[1]\n",
    "0[1]\n",
    "0\n0[1]\n",
    "0Array[1]\n0Array\n0\n0\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
