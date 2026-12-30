use Test;
use MONKEY-SEE-NO-EVAL;

# The accessor on the left of a method call runs once, whatever the arguments write.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 20;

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

shows Q«my class Q { has $.pop is rw; method go(@l) { @l.pop.indent(self.set) }; method set { $!pop = 1; 0 } }; my @q = <a b c d>; say Q.new.go(@q), @q»,
    "d[a b c]\n";
shows Q«my class Q { has $.pop is rw; method go(@l) { @l.pop.indent(self.set) }; method set { $!pop = 1; 0 } }; my @q = <a b c d>; sub f(@l, $o) { @l.pop.indent($o.set) }; say f(@q, Q.new), @q»,
    "d[a b c]\n";
shows Q«my class A { has $.x is rw = 5; method w { $!x = 1; 0 } }; my class B { has $.n = 0; method FALLBACK($n) { $!n++; "f$n" }; method go { $.x.indent(A.new.w) ~ $!n } }; say B.new.go»,
    "fx1\n";
shows Q«my class A { has $.x is rw = 5; method w { $!x = 1; 0 } }; my class B { has $.n = 0; method FALLBACK($n) { $!n++; "f$n" } }; my $b = B.new; say $b.x.indent(A.new.w), $b.n»,
    "fx1\n";
shows Q«my class A { has $.x is rw = "a"; method w { $!x = "b"; 0 }; method go { self.x.indent(self.w) } }; my class B is A { has $.n = 0; method x { callsame; $!n++; "z" } }; my $b = B.new; say $b.go, $b.n»,
    "z1\n";
shows Q«my class A { has $.x is rw = "a"; method w { $!x = "b"; 0 }; method go { self.x.indent(self.w) } }; say A.new.go»,
    "b\n";
shows Q«my class A { has $.x is rw = "a"; method w { $!x = "b"; 0 }; method go { $.x.indent(self.w) } }; say A.new.go»,
    "b\n";
shows Q«my role R { has $.x is rw = "a"; method w { $!x = "b"; 0 }; method go { $.x.indent(self.w) } }; my class A does R { }; say A.new.go»,
    "b\n";
shows Q«my class A { has $.x is rw = "a" }; my class B is A { method w { $.x = "b"; 0 }; method go { $.x.indent(self.w) } }; say B.new.go»,
    "b\n";
shows Q«my class A { has $.x is rw = 5; method w { $!x = 1; 0 } }; my class B { has $.n = 0; method go { $.x.indent(A.new.w) } }; my $b = B.new but role { method x { say "x"; "r" } }; say $b.go»,
    "x\nr\n";
shows Q«my class C { has $.s is rw = 'abcx'; method sw { $!s = 'xyzw'; 1 }; method go { $.s[0].substr(self.sw) } }; say C.new.go»,
    "yzw\n";
shows Q«my class C { has $.s is rw = ['abcx']; method sw { $!s[0] = 'xyzw'; 1 }; method go { $.s[0].substr(self.sw) } }; say C.new.go»,
    "yzw\n";
shows Q«my class C { has $.s = ['abcx']; method sw { $!s[0] = 'xyzw'; 1 }; method go { $.s[0].substr(self.sw) } }; say C.new.go»,
    "yzw\n";
shows Q«my class C { has $.s = 'abcx'; method sw { $!s = 'xyzw'; 1 }; method go { $.s[0].substr(self.sw) } }; say C.new.go»,
    "bcx\n";
shows Q«my class C { has $.s is rw = ['abcx']; method sw { $!s[0] = 'xyzw'; 1 }; method go { self.s[0].substr(self.sw) } }; say C.new.go»,
    "yzw\n";
shows Q«my class C { has $.s is rw = {a => 'abcx'}; method sw { $!s<a> = 'xyzw'; 1 }; method go { $.s<a>.substr(self.sw) } }; say C.new.go»,
    "yzw\n";
shows Q«my class C { has $.s is rw = [['abcx'],]; method sw { $!s[0][0] = 'xyzw'; 1 }; method go { $.s[0][0].substr(self.sw) } }; say C.new.go»,
    "yzw\n";
shows Q«my class C { has $.s is rw = [[1],]; method sw { $!s[0] = [2]; 1 }; method go { $.s[0].map({ $_ + self.sw }) } }; say C.new.go»,
    "(2)\n";
shows Q«my class C { has $.s is rw = 'abcx'; method sw { $!s = 'xyzw'; 1 } }; my $o = C.new; say $o.s[0].substr($o.sw)»,
    "yzw\n";
shows Q«my class C { has $.s is rw = ['abcx']; method sw { $!s[0] = 'xyzw'; 1 } }; my $o = C.new; say $o.s[0].substr($o.sw)»,
    "yzw\n";
