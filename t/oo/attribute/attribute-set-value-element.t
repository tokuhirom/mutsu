use Test;
use MONKEY-SEE-NO-EVAL;

# Attribute.set_value binds the container it is given
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 28;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q«my class D { has $.x is rw }; my $a = D.^attributes[0]; my $o = D.new; my @x = 1, 2; $a.set_value($o, @x[0]); @x[0] = 40; say $o.x; $o.x = 5; say @x»,
    "40\n[5 2]\n";
shows Q«my class D { has $.x is rw }; my $a = D.^attributes[0]; my $o = D.new; my %x = a => 1; $a.set_value($o, %x<a>); %x<a> = 40; say $o.x; $o.x = 5; say %x»,
    "40\n\{a => 5}\n";
shows Q«my class D { has $.x is rw }; my $a = D.^attributes[0]; my $o = D.new; my @x = 1, 2; $a.set_value($o, @x[5]); say $o.x; $o.x = 5; say @x»,
    "(Any)\n[1 2 (Any) (Any) (Any) 5]\n";
shows Q«my class D { has $.x is rw }; my $a = D.^attributes[0]; my $o = D.new; my %x; $a.set_value($o, %x<a><b>); say $o.x; $o.x = 5; say %x»,
    "(Any)\n\{a => \{b => 5}}\n";
shows Q«my class D { has $.x is rw }; my $a = D.^attributes[0]; my $o = D.new; my @x = [1,2],3; $a.set_value($o, @x[0][1]); $o.x = 5; say @x»,
    "[[1 5] 3]\n";
shows Q«my class D { has $.x is rw }; my $a = D.^attributes[0]; my $o = D.new; my @x = 1, 2; $a.set_value($o, @x[0,1]); say $o.x»,
    "(1 2)\n";
shows Q«my class D { has $.x is rw }; my $a = D.^attributes[0]; my $o = D.new; my $x = 1; $a.set_value($o, $x); $x = 40; say $o.x»,
    "40\n";
shows Q«my class D { has Int $.x is rw }; my $a = D.^attributes[0]; my $o = D.new; my @x = 1, 2; $a.set_value($o, @x[0]); $o.x = 5; say @x; $o.x = "a"; say @x»,
    "[5 2]\n[a 2]\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my @x = 1, 2; D.^attributes[0].set_value($o, @x[0]); @x[0] = 40; say $o.x»,
    "40\n";
shows Q«my class V { method set_value($a, $b) { $b.VAR.^name } }; my @x = 1, 2; say V.new.set_value(1, @x[0])»,
    "Scalar\n";
shows Q«my class V { method set_value($a, $b is rw) { $b = 9 } }; my @x = 1, 2; V.new.set_value(1, @x[0]); say @x»,
    "[9 2]\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my @x = 1, 2; for D.^attributes -> $a { for @x.keys -> $i { $a.set_value($o, @x[$i]) } }; @x[1] = 7; say $o.x»,
    "7\n";
shows Q«my class D { has $.x is rw; has @.y; has %.z }; my $o = D.new; my @x = [1,2],{a=>1}; D.^attributes[1].set_value($o, @x[0]); D.^attributes[2].set_value($o, @x[1]); $o.y.push(3); $o.z<b> = 2; say @x»,
    "[[1 2 3] \{a => 1, b => 2}]\n";
shows Q«my class E { has $.p is rw }; my class D { has $.x is rw }; my $o = D.new; my $e = E.new(p => 1); D.^attributes[0].set_value($o, $e.p); $e.p = 5; say $o.x»,
    "5\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my int @x = 1, 2; D.^attributes[0].set_value($o, @x[0]); @x[0] = 5; say $o.x»,
    "5\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; D.^attributes[0].set_value($o, my $z = 3); $z = 4; say $o.x»,
    "4\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my @x = 1; sub f(\c) { D.^attributes[0].set_value($o, c) }; f(@x[0]); @x[0] = 4; say $o.x»,
    "4\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my @x = 1,2; my $a = D.^attributes[0]; $a.set_value($o, @x.first); @x[0] = 4; say $o.x»,
    "4\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my @x = 1,2; my $a = D.^attributes[0]; $a.set_value($o, (@x[0])); @x[0] = 4; say $o.x»,
    "4\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my @x = 1,2; my $a = D.^attributes[0]; my $m = "set_value"; $a."$m"($o, @x[0]); @x[0] = 4; say $o.x»,
    "4\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my @x = 1,2; my $a = D.^attributes[0]; $a.?set_value($o, @x[0]); @x[0] = 4; say $o.x»,
    "4\n";
shows Q«sub f(\c) { Pair.new('k', c) }; my @x = 1; my $p = f(@x[0]); @x[0] = 4; say $p»,
    "k => 4\n";
shows Q«sub f(\c) { my $m = 'new'; Pair.new('k', c) }; my $x = 1; my $p = f($x); $x = 4; say $p»,
    "k => 4\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; sub f(\c) { my $a = D.^attributes[0]; $a.set_value($o, c) }; my $z = 1; f($z); $z = 4; say $o.x»,
    "4\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my $a = D.^attributes[0]; my $z; $a.set_value($o, $z = 3); $z = 4; say $o.x»,
    "4\n";
shows Q«my class D { has $.x is rw }; my $o = D.new; my $a = D.^attributes[0]; $a.set_value($o, my $z = 3); $z = 4; say $o.x»,
    "4\n";
shows Q«my class D { has $.x is rw; method b { $!x := 5 } }; my $o = D.new; $o.b; my $a = D.^attributes[0]; my $z = 3; $a.set_value($o, $z); $o.x = 4; say $z»,
    "4\n";
shows Q«my class D { has Int $.x is rw }; my $o = D.new; my $a = D.^attributes[0]; my %h; $a.set_value($o, %h<a>); $o.x++; say %h; my $p = $o.clone; $p.x++; say %h»,
    "\{a => 1}\n\{a => 1}\n";
