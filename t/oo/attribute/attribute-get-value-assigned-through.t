use Test;
use MONKEY-SEE-NO-EVAL;

# `Attribute.get_value` answers the container of the attribute.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 11;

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

shows Q:to/CODE/, "A.new(u => \"a\", p => 5)\nA.new(u => \"a\", p => 7)\nA.new(u => \"a\", p => Int)\nA.new(u => Str, p => Int)\n";
    my class A { has Str $.u is rw; has Int $.p is rw }; my $o = A.new(:p(5)); my @f = A.^attributes; my class F { has $.attribute; method of($o) is raw { $!attribute.get_value: $o }; method set($o, $v) { $!attribute.get_value($o) = $v } }; my @g = @f.map({ F.new(attribute => $_) }); @g[0].set($o, "a"); say $o; @g[1].of($o) = 7; say $o; @g[1].of($o) = Nil; say $o; @g[0].of($o) = Nil; say $o
    CODE

shows Q:to/CODE/, "A.new(u => \"b\")\nA.new(u => Str)\nA.new(u => Str)\n";
    my class A { has Str $.u is rw }; my $o = A.new(:u<a>); my $a = A.^attributes[0]; $a.get_value($o) = "b"; say $o; $a.get_value($o) = Nil; say $o; $a.get_value($o) = Str; say $o
    CODE

shows Q:to/CODE/, "A.new(u => \"b\")\nA.new(u => Str)\nA.new(u => \"c\")\n";
    my class A { has Str $.u is rw }; my $o = A.new(:u<a>); my $a = A.^attributes[0]; sub of is raw { $a.get_value($o) }; of() = "b"; say $o; of() = Nil; say $o; of() = "c"; say $o
    CODE

shows Q:to/CODE/, "A.new(u => \"b\")\nA.new(u => \"c\")\n";
    my class A { has Str $.u is rw }; my $o = A.new; my $a = A.^attributes[0]; sub of is raw { $a.get_value($o) }; $a.get_value($o) = "b"; say $o; of() = "c"; say $o
    CODE

shows Q:to/CODE/, "A.new(u => Str, v => Int)\nA.new(u => Str, v => Int)\n";
    my class A { has Str $.u is rw; has Int $.v }; my $o = A.new; for A.^attributes -> $a { sub of is raw { $a.get_value($o) }; of() = Nil; say $o }
    CODE

shows Q:to/CODE/, "A.new(u => \"d\")\n";
    my class A { has Str $.u is rw is default("d") }; my $o = A.new(:u<x>); my $a = A.^attributes[0]; $a.get_value($o) = Nil; say $o
    CODE

shows Q:to/CODE/, "A.new(u => Any)\nA.new(u => 5)\nA.new(u => Any)\n";
    my class A { has $.u is rw }; my $o = A.new(:u<x>); my $a = A.^attributes[0]; $a.get_value($o) = Nil; say $o; my $c := $a.get_value($o); $c = 5; say $o; $c = Nil; say $o
    CODE

shows Q:to/CODE/, "A.new(u => 42)\nX::Assignment::ROCannot modify an immutable Int (42)\nA.new(u => 42)\n";
    my class A { has $.u }; my $o = A.new; my $a = A.^attributes[0]; $a.set_value($o, 42); say $o; try { $a.get_value($o) = 7; CATCH { default { say .^name, .message } } }; say $o
    CODE

shows Q:to/CODE/, "X::TypeCheck::Assignment\nType check failed in assignment to \$!u; expected Int but got Str (\"s\")\nA.new(u => Int)\nERR Type check failed in assignment to \$!u; expected Int but got Array ([1, 2])";
    my class A { has Int $.u is rw }; my $o = A.new; my $a = A.^attributes[0]; try { $a.get_value($o) = "s"; CATCH { default { say .^name; say .message.lines[0] } } }; say $o; $a.get_value($o) = [1,2]; say $o
    CODE

shows Q:to/CODE/, "A.new(u => [1, 2])\nA.new(u => [Any])\nA.new(u => [Any, 3])\n";
    my class A { has @.u is rw }; my $o = A.new; my $a = A.^attributes[0]; $a.get_value($o) = 1,2; say $o; $a.get_value($o) = Nil; say $o; $a.get_value($o).push(3); say $o
    CODE

shows Q:to/CODE/, "A.new(u => \{:a(Bool::True), :b(Bool::True)}, v => Any)\nA.new(u => \{:a(Bool::True), :b(Bool::True)}, v => \$[1, 2])\nA.new(u => \{:a(Bool::True), :b(Bool::True)}, v => \$[1, 2, 3])\nA.new(u => \{:a(Bool::True), :b(Bool::True)}, v => 6)\nA.new(u => \{:a(Bool::True), :b(Bool::True)}, v => 11)\n";
    my class A { has %.u is rw; has $.v is rw }; my $o = A.new; my $a = A.^attributes[0]; $a.get_value($o) = :a, :b; say $o; $a = A.^attributes[1]; $a.get_value($o) = [1,2]; say $o; $a.get_value($o).push(3); say $o; $a.get_value($o)++ if 0; $a.get_value($o) = 5; $a.get_value($o)++; say $o; $a.get_value($o) += 5; say $o
    CODE
