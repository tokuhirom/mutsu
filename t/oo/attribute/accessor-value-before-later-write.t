use Test;
use MONKEY-SEE-NO-EVAL;

# What an accessor on the left answers when a later operand writes its attribute.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 56;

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

shows Q«my class I { has $.id; method t($x) { "$!id $x" } }; my class O { has $.in is rw; method swap($t) { $!in = $t; 7 } }; my $o = O.new(in => I.new(id => 1)); say $o.in.t($o.swap(I.new(id => 2)))»,
    "2 7\n";
shows Q«my class I { has $.id; method t($x) { "$!id $x" } }; my class O { has $.in is rw; method swap($t) { $!in = $t; 7 }; method l($t) { $.in.t(self.swap($t)) } }; say O.new(in => I.new(id => 1)).l(I.new(id => 2))»,
    "2 7\n";
shows Q«my class I { has $.id; method t($x) { "$!id $x" } }; my class O { has $.in is rw; method swap($t) { $!in = $t; 7 }; method l($t) { self.in.t(self.swap($t)) } }; say O.new(in => I.new(id => 1)).l(I.new(id => 2))»,
    "2 7\n";
shows Q«my class I { has $.id; method t($x) { "$!id $x" } }; my class O { has $.in; method swap($t) { $!in = $t; 7 }; method l($t) { $!in.t(self.swap($t)) } }; say O.new(in => I.new(id => 1)).l(I.new(id => 2))»,
    "2 7\n";
shows Q«my class I { has $.id; method t($x) { "$!id $x" } }; my class O { has $.in; method swap($t) { $!in = $t; 7 }; method l($t) { $.in.t(self.swap($t)) } }; say O.new(in => I.new(id => 1)).l(I.new(id => 2))»,
    "1 7\n";
shows Q«my class I { has $.id; method t($x) { "$!id $x" } }; my class O { has $.in; method swap($t) { $!in = $t; 7 }; method l($t) { self.in.t(self.swap($t)) } }; say O.new(in => I.new(id => 1)).l(I.new(id => 2))»,
    "1 7\n";
shows Q«my class O is rw { has $.s = "ab"; method sw { $!s = "xyz"; 1 }; method l { $.s.substr(self.sw) } }; say O.new.l»,
    "yz\n";
shows Q«my class O { has $!s = "ab"; method s is rw { $!s }; method sw { $!s = "xyz"; 1 }; method l { $.s.substr(self.sw) } }; say O.new.l»,
    "yz\n";
shows Q«my class O { has $!s = "ab"; method s { $!s }; method sw { $!s = "xyz"; 1 }; method l { $.s.substr(self.sw) } }; say O.new.l»,
    "b\n";
shows Q«my class O { has $.a = [1]; method sw { $!a = [5,6]; 1 }; method l { self.a.push(self.sw); $!a } }; say O.new.l»,
    "[5 6]\n";
shows Q«my class O { has $.a is rw = [1,2]; method sw { $!a = [5,6]; 1 }; method l { self.a.AT-POS(self.sw) } }; say O.new.l»,
    "6\n";
shows Q«my class O { has $.a is rw = [1]; method sw { $!a = [5,6]; 1 }; method l { self.a.map({ $_ + self.sw }) } }; say O.new.l»,
    "(2)\n";
shows Q«my class O { has $.a is rw = [1]; method sw { $!a = [5,6]; 1 }; method l { self.a.push(self.sw); $!a } }; say O.new.l»,
    "[5 6 1]\n";
shows Q«my class O { has $.s = "ab"; method sw { $!s = "xyz"; 1 }; method l { $.s.substr(self.sw) } }; say O.new.l»,
    "b\n";
shows Q«my class O { has $.s = "ab"; method sw { $!s = "xyz"; 1 }; method l { self.s.substr(self.sw) } }; say O.new.l»,
    "b\n";
shows Q«my class O { has $.s is rw = "ab"; method sw { $!s = "xyz"; 1 } }; my $o = O.new; say $o.s.substr($o.sw)»,
    "yz\n";
shows Q«my class O { has $.s is rw = "ab"; method sw { $!s = "xyz"; 1 }; method l { $.s.?substr(self.sw) } }; say O.new.l»,
    "yz\n";
shows Q«my class O { has $.s is rw = "ab"; method sw { $!s = "xyz"; 1 }; method l { $.s.substr(self.sw) } }; say O.new.l»,
    "yz\n";
shows Q«my class O { has $.s is rw = "ab"; method sw { $!s = "xyz"; 1 }; method l { $.s.substr(self.sw).uc.substr(0) } }; say O.new.l»,
    "YZ\n";
shows Q«my class O { has $.s is rw = "ab"; method sw { $!s = "xyz"; 1 }; method l { self.s.substr(self.sw) } }; say O.new.l»,
    "yz\n";
shows Q«my class P is rw { has $.x = 2; method inc() { $!x++; $!x }; method a() { $.x + self.inc } }; say P.new.a»,
    "6\n";
shows Q«my class P { has $!n = 0; method x() { $!n++; 10 }; method inc() { $!n++; $!n }; method a() { $.x + self.inc } }; say P.new.a»,
    "12\n";
shows Q«my class P { has $!x = 1; method x() is rw { $!x }; method inc() { $!x++; $!x }; method a() { $.x + self.inc } }; say P.new.a»,
    "4\n";
shows Q«my class P { has $!x = 1; method x() is rw { $!x }; method inc() { $!x++; $!x }; method a() { self.x + self.inc } }; say P.new.a»,
    "4\n";
shows Q«my class P { has $.a = [1,2]; method inc() { $!a = [5,6]; 1 }; method a2() { $.a[0] + self.inc } }; say P.new.a2»,
    "2\n";
shows Q«my class P { has $.a = [1,2]; method inc() { $!a = [5,6]; 1 }; method a2() { self.a[0] + self.inc } }; say P.new.a2»,
    "2\n";
shows Q«my class P { has $.a = [1,2]; method inc() { $!a[0]++; $!a[0] }; method a2() { $.a[0] + self.inc } }; say P.new.a2»,
    "4\n";
shows Q«my class P { has $.a = [1,2]; method inc() { $!a[0]++; $!a[0] }; method a2() { self.a[0] + self.inc } }; say P.new.a2»,
    "4\n";
shows Q«my class P { has $.a = {x => 1}; method a2() { $.a<x> + ($.a<x> = 5) } }; say P.new.a2»,
    "10\n";
shows Q«my class P { has $.a = {x => 1}; method inc() { $!a<x>++; $!a<x> }; method a2() { $.a<x> + self.inc } }; say P.new.a2»,
    "4\n";
shows Q«my class P { has $.a = {x => {y => 1}}; method inc() { $!a<x><y>++; $!a<x><y> }; method a2() { $.a<x><y> + self.inc } }; say P.new.a2»,
    "4\n";
shows Q«my class P { has $.ro = 2; method a() { $!ro + ($!ro = 7) } }; say P.new.a»,
    "14\n";
shows Q«my class P { has $.ro = 2; method a() { $.ro + ($!ro = 7) } }; say P.new.a»,
    "9\n";
shows Q«my class P { has $.ro = 2; method g($a, $b) { "$a $b" }; method inc() { $!ro++; $!ro }; method a() { self.g($.ro, self.inc) } }; say P.new.a»,
    "2 3\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { $($.ro) + self.inc } }; say P.new.a»,
    "5\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { $.ro + self.inc } }; say P.new.a»,
    "5\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { $.ro == self.inc } }; say P.new.a»,
    "False\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { $.ro ?? $.ro + self.inc !! 0 } }; say P.new.a»,
    "5\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { $.ro min self.inc } }; say P.new.a»,
    "2\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { $.ro ~ "-" ~ self.inc } }; say P.new.a»,
    "2-3\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { $.ro.item + self.inc } }; say P.new.a»,
    "5\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { ($.ro // 1) + self.inc } }; say P.new.a»,
    "5\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { ($.ro, self.inc) } }; say P.new.a»,
    "(2 3)\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { (1 ?? $.ro !! 0) + self.inc } }; say P.new.a»,
    "5\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { [$.ro, self.inc] } }; say P.new.a»,
    "[2 3]\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { my %h = a => $.ro, b => self.inc; %h.sort.gist } }; say P.new.a»,
    "(a => 2 b => 3)\n";
shows Q«my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { say $.ro, self.inc; "{$.ro}{self.inc}" } }; say P.new.a»,
    "23\n34\n";
shows Q«my class P { has $.x = 2; method a() { my $c = { $.x + ($!x = 5) }; $c() } }; say P.new.a»,
    "7\n";
shows Q«my class P { has $.x = 2; method inc() { $!x++; $!x }; method a() { say $.x, self.inc, $.x } }; P.new.a»,
    "233\n";
shows Q«my class P { has $.x = 2; method inc() { $!x++; True }; method a() { $.x ~~ (self.inc ?? 3 !! 9) } }; say P.new.a»,
    "False\n";
shows Q«my class P { has $.x = Nil; method inc() { $!x = 9; $!x }; method a() { $.x // self.inc } }; say P.new.a»,
    "9\n";
shows Q«my class P { has $.x = [1,2]; method inc() { $!x = 9; $!x }; method a() { ($.x, self.inc).raku } }; say P.new.a»,
    "(\$[1, 2], 9)\n";
shows Q«my class P { has $.x is rw = 2; method inc() { $!x++; True }; method a() { $.x ~~ (self.inc ?? 3 !! 9) } }; say P.new.a»,
    "True\n";
shows Q«my class Q { has $.x = 2; method inc() { $!x++; $!x } }; my class P is Q { method a() { $.x + self.inc } }; say P.new.a»,
    "5\n";
shows Q«my role R { has $.x = 2; method inc() { $!x++; $!x }; method a() { $.x + self.inc } }; my class P does R { }; say P.new.a»,
    "5\n";
shows Q«sub f($a, $b) { "$a $b" }; my class P { has $.ro = 2; method inc() { $!ro++; $!ro }; method a() { f($.ro, self.inc) } }; say P.new.a»,
    "2 3\n";
