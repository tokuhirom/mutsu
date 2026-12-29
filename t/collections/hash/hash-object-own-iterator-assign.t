use Test;
use MONKEY-SEE-NO-EVAL;

# A hash is filled from the own iterator of a hash object.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 2;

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

shows Q:to/CODE/, "\{\"1\" => 5, \"2\" => 5}\n";
    my class H is Hash { method pairs { (1,2).map({ Pair.new($_, 5) }).Seq }; method iterator { self.pairs.iterator }; method list { self.pairs.List } }; my $h = H.new; my %g = $h; say %g.raku
    CODE

shows Q:to/CODE/, "\{\"1\" => 5, \"2\" => 5}\n";
    my class H is Hash { method iterator { (1,2).map({ Pair.new($_, 5) }).iterator }; method list { (1,2).map({ Pair.new($_, 5) }).List } }; my $h = H.new; my %g = $h; say %g.raku
    CODE
