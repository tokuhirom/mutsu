use Test;
use MONKEY-SEE-NO-EVAL;

# a typed dynamic variable of a rule is seen by the tokens it calls
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 21;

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

shows Q«my grammar Gr { token TOP { :my $*B = 1; <?{ $*B }> . }; }; say Gr.parse("a").Str»,
    "a\n";
shows Q«my grammar Gr { token TOP { :my $*B = 1; { $*B = 2 } . { say $*B } }; }; say Gr.parse("a").Str»,
    "2\na\n";
shows Q«my grammar Gr { token TOP { :my $*B = 1; [ <a> ] { say $*B } }; token a { . { $*B = 5 } } }; say Gr.parse("a").Str»,
    "5\na\n";
shows Q«my grammar Gr { token TOP { :my Int $*B = 1; <b> { say $*B } }; token b { . { say $*B } } }; say Gr.parse("a").Str»,
    "1\n1\na\n";
shows Q«my grammar Gr { token TOP { :my Int $*B = 1; <b> { say $*B } }; token b { <?{ $*B }> . } }; say Gr.parse("a").Str»,
    "1\na\n";
shows Q«my grammar Gr { token TOP { :my Int $*B = 1; <b> { say $*B } }; token b { . { $*B = 5 } } }; say Gr.parse("a").Str»,
    "5\na\n";
shows Q«my grammar Gr { token TOP { <c>+ }; token c { :my Int $*B = 1; <b> }; token b { . { $*B = 5 } } }; say Gr.parse("aa").Str»,
    "aa\n";
shows Q«my grammar Gr { token TOP { :my Int $*B = 1; [ <b> || <c> ] { say $*B } }; token b { <?{ $*B == 2 }> . }; token c { . { $*B++ } } }; say Gr.parse("a").Str»,
    "2\na\n";
shows Q«my grammar Gr { token TOP { :my Int @*B = 1; <b> { say @*B } }; token b { . { @*B.push(2) } } }; say Gr.parse("a").Str»,
    "[1 2]\na\n";
shows Q«my grammar Gr { token TOP { :my Int:D $*B = 1; :my Str $*C = "q"; <b> { say $*B, $*C } }; token b { . { $*B = 5; $*C ~= "r" } } }; say Gr.parse("a").Str»,
    "5qr\na\n";
shows Q«my grammar Gr { rule TOP { :my Int $*B = 1; <b> { say $*B } }; method b { $*B = 7; self.c }; token c { . } }; say Gr.parse("a").Str»,
    "7\na\n";
shows Q«my grammar Gr { token TOP { :my Array[Int] $*B = Array[Int].new(1,2); <b> { say $*B } }; token b { . { $*B.push(3) } } }; say Gr.parse("a").Str»,
    "[1 2 3]\na\n";
shows Q«my grammar Gr { token TOP { :my Int $*B; <b> { say $*B } }; token b { . { $*B //= 3 } } }; say Gr.parse("a").Str»,
    "3\na\n";
shows Q«my grammar Gr { token TOP { :my Int %*B = a => 1; <b> { say %*B } }; token b { . { %*B<b> = 3 } } }; say Gr.parse("a").Str»,
    "\{a => 1, b => 3}\na\n";
shows Q«my grammar Gr { token TOP { :my Int(Str) $*B = "5"; <b> { say $*B.^name } }; token b { . { $*B = "7" } } }; say Gr.parse("a").Str»,
    "Int\na\n";
shows Q«my grammar Gr { token TOP { <c>+ }; token c { :my Int $*N = 0; [ 'a' { $*N++ } <d> | 'b' ] { print $*N } }; token d { 'x' { $*N++ } } }; say Gr.parse("axbax").Str»,
    "202axbax\n";
shows Q«my $*B = 9; my grammar Gr { token TOP { :my Int $*B = 1; <b> }; token b { . { $*B = 3 } } }; Gr.parse("a"); say $*B»,
    "9\n";
shows Q«subset P of Int where * > 0; my grammar Gr { token TOP { :my P $*B = 1; <b> }; token b { . { say $*B; $*B = 3; say $*B } } }; Gr.parse("a");»,
    "1\n3\n";
shows Q«my grammar Gr { proto token t {*}; token t:sym<a> { :my Int $*B = 4; <b> }; token b { . { say $*B } }; token TOP { <t>+ } }; Gr.parse("ab")»,
    "4\n4\n";
shows Q«my grammar Gr { token TOP { [ :my Int $*B = 4; <b> ]+ }; token b { . { say $*B++ } } }; Gr.parse("ab")»,
    "4\n4\n";
shows Q«my grammar Gr { token TOP($n) { :my Int $*B = $n; <b> }; token b { . { say $*B } } }; Gr.parse("a", args => (7,))»,
    "7\n";
