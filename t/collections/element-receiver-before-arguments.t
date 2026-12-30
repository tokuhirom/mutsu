use Test;
use MONKEY-SEE-NO-EVAL;

# The element on the left of a method call is found before the arguments run and read after them.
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

shows Q«my class A { has $.s = ['abcx','q']; method sw { $!s = 'xyzw'; 1 }; method a { $.s[0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"bcx\"\n\"xyzw\"\n";
shows Q«my class A { has $.s = ['abcx','q']; method sw { $!s[0] = 'xyzw'; 1 }; method a { $.s[0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"yzw\"\n[\"xyzw\", \"q\"]\n";
shows Q«my class A { has $.s = ['abcx','q']; method sw { $!s[0] = 'xyzw'; 1 }; method a { self.s[0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"yzw\"\n[\"xyzw\", \"q\"]\n";
shows Q«my class A { has $.s is rw = 'abcx'; method sw { $!s = 'xyzw'; 1 } }; my $o = A.new; say (try $o.s[0].substr($o.sw)).raku; say $o.s.raku»,
    "\"yzw\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = 'abcx'; method sw { $!s[0] = 'xyzw'; 1 } }; my $o = A.new; say (try $o.s[0].substr($o.sw)).raku; say $o.s.raku»,
    "\"yzw\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s = 'xyzw'; 1 } }; my $o = A.new; say (try $o.s[0].substr($o.sw)).raku; say $o.s.raku»,
    "\"bcx\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s = 'xyzw'; 1 }; method a { $.s[0,1].join(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"abcx1q\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s = 'xyzw'; 1 }; method a { $.s[0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"bcx\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s = 'xyzw'; 1 }; method a { $.s[1].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s = 'xyzw'; 1 }; method a { self.s[0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"bcx\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s = ['xyzw','r']; 1 }; method a { $.s[0,1].join(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"abcx1q\"\n\$[\"xyzw\", \"r\"]\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s = ['xyzw','r']; 1 }; method a { $.s[0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"bcx\"\n\$[\"xyzw\", \"r\"]\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s[0] = 'xyzw'; 1 } }; my $o = A.new; say (try $o.s[0].substr($o.sw)).raku; say $o.s.raku»,
    "\"yzw\"\n\$[\"xyzw\", \"q\"]\n";
shows Q«my class A { has $.s is rw = ['abcx','q']; method sw { $!s[0] = 'xyzw'; 1 }; method a { $.s[0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"yzw\"\n\$[\"xyzw\", \"q\"]\n";
shows Q«my class A { has $.s is rw = [['abcx'],['q']]; method sw { $!s = 'xyzw'; 1 }; method a { $.s[0].join(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"abcx\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = [['abcx'],['q']]; method sw { $!s = 'xyzw'; 1 }; method a { $.s[0][0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"bcx\"\n\"xyzw\"\n";
shows Q«my class A { has $.s is rw = [['abcx'],['q']]; method sw { $!s = ['xyzw','r']; 1 }; method a { $.s[0][0].substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"bcx\"\n\$[\"xyzw\", \"r\"]\n";
shows Q«my class A { has $.s is rw = {a=>'abcx'}; method sw { $!s = {a=>'xyzw'}; 1 }; method a { $.s<a>.substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"bcx\"\n\$\{:a(\"xyzw\")}\n";
shows Q«my class A { has $.s is rw = {a=>'abcx'}; method sw { $!s = {a=>'xyzw'}; 1 }; method a { $.s<b>.join(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"\"\n\$\{:a(\"xyzw\")}\n";
shows Q«my class A { has $.s is rw = {a=>'abcx'}; method sw { $!s<a> = 'xyzw'; 1 }; method a { $.s<a>.substr(self.sw) } }; my $o = A.new; say (try $o.a).raku; say $o.s.raku»,
    "\"yzw\"\n\$\{:a(\"xyzw\")}\n";
