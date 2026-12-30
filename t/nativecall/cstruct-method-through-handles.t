use Test;
use MONKEY-SEE-NO-EVAL;

# A method that `handles` reaches reads the present fields of a CStruct
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 4;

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

shows Q«my class R is rw { has $.top; method e { my $o = self.new(:$!top); $o.top += 5; $o }; method List handles <Array> { ($!top, $!top) } }; my $r = R.new(top => 3e0); say $r.Array; my $q = $r.e; say $q.Array; say $q.List; say $r.Array; my $z = $r.e; say $z.Array»,
    "[3 3]\n[8 8]\n(8 8)\n[3 3]\n[8 8]\n";
shows Q«my class R { has $.top; method List handles <Array> { ($!top, $!top) } }; my $r = R.new(top => 3); say $r.Array; my $q = R.new(top => 4); say $q.Array; say $r.Array; my $z = R.new(top => 5); say $z.Array»,
    "[3 3]\n[4 4]\n[3 3]\n[5 5]\n";
shows Q«my class R is repr('CStruct') { has num32 $.top; method List handles <Array> { ($!top, $!top) } }; my $r = R.new(top => 3e0); say $r.Array; my $q = R.new(top => 4e0); say $q.Array; say $r.Array; my $z = R.new(top => 5e0); say $z.Array»,
    "[3 3]\n[4 4]\n[3 3]\n[5 5]\n";
shows Q«my class R is rw is repr('CStruct') { has num32 $.top; method e { my $o = self.new(:$!top); $o.top += 5; $o }; method List handles <Array> { ($!top, $!top) } }; my $r = R.new(top => 3e0); say $r.Array; my $q = $r.e; say $q.Array; say $q.List; say $r.Array; my $z = $r.e; say $z.Array»,
    "[3 3]\n[8 8]\n(8 8)\n[3 3]\n[8 8]\n";
