use Test;
use MONKEY-SEE-NO-EVAL;

# An exception that a CATCH resumed or left is in the $! of the scope the CATCH stands in, whatever called the code that threw it (#25653).
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 45;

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

shows Q«sub f { EVAL q[die 'x']; say $!.^name }; sub c { f; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«sub f { my @l = (1,2).map({ die 'm' if $_ == 1; $_ }); say $!.^name }; sub c { f; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«sub f { die 'x'; say $!.^name }; sub c { my @l = (1,2).map({ f; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nNil\nX::AdHoc\n";
shows Q«sub f { die 'x'; say $!.^name }; sub c { EVAL 'f(); say $!.^name'; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\nX::AdHoc\n";
shows Q«sub f { die 'x'; say $!.^name }; sub c { my @l = (1,2).map({ f; say $!.^name; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\nNil\nX::AdHoc\nX::AdHoc\n";
shows Q«sub c { EVAL 'die 5; say $!.^name'; say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\nX::AdHoc\n";
shows Q«sub c { my @l = (1,2).map({ die 'x' if $_ == 1; say $!.^name; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\nX::AdHoc\nX::AdHoc\n";
shows Q«sub f { EVAL q[EVAL q<die 'x'; say $!.^name>; say $!.^name]; say $!.^name }; sub c { f; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nNil\nNil\nX::AdHoc\n";
shows Q«sub f { my @l = (1,2).map({ my @m = (3,4).map({ die 'm' if $_ == 3; $_ }); $_ }); say $!.^name }; sub c { f; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«sub f { die 'x' }; sub c { my @l = (1,2).map({ my @m = (3,4).map({ f; $_ }); say $!.^name; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\nX::AdHoc\nX::AdHoc\n";
shows Q«sub f { die 'x' }; sub c { { my @l = (1,2).map({ f; $_ }); CATCH { default { } } }; say $!.^name; }; c;»,
    "X::AdHoc\n";
shows Q«sub f { EVAL q[die 'x'] }; sub c { { f; CATCH { default { } } }; say $!.^name; }; c;»,
    "X::AdHoc\n";
shows Q«sub f { "a" ~~ /a { die 'x' }/; say $!.^name }; sub c { f; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«sub f { die 'x'; say $!.^name }; sub c { "a" ~~ /a { f }/; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«sub c { my @l = gather { die 'x'; take 1 }; say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my @l = (2,1).sort({ die 'x' if $^a == 2; $^a <=> $^b }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my @l = (2,1).grep({ die 'x' if $_ == 2; True }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my @l = (2,1).first({ die 'x' if $_ == 2; True }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«multi sub infix:<zz>($a, $b) { die 'x'; 5 }; sub c { my $l = 1 zz 2; say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my $p := Proxy.new(FETCH => { die 'x'; 5 }, STORE => -> $, $ { }); my $v = $p + 1; say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«class A { method m { EVAL 'die 5'; say $!.^name } }; sub c { A.new.m; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«sub f { die 'x' }; sub c { for 1..2 { EVAL 'f()'; say $!.^name }; say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\nX::AdHoc\nX::AdHoc\n";
shows Q«sub f { die 'x' }; sub g { my @l = (1,2).map({ f; $_ }); say $!.^name }; sub c { g; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«my $r = ''; sub f { die 'x' }; my @l = (1,2).map({ f; $_ }); say $!.^name; CATCH { default { .resume } }»,
    "X::AdHoc\n";
shows Q«sub c { my @l = gather { die 'x'; take 1 }; try 1; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\n";
shows Q«sub c { my @l = gather { die 'x'; take 1 }; try die 5; say $!.message; CATCH { default { .resume } } }; c;»,
    "5\n";
shows Q«sub c { my @l = gather { die 'x'; take 1 }; { say $!.^name }; my $e = $!; say $e.message; say "a$!"; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\nx\nax\n";
shows Q«sub c { my @l = gather { die 'x'; take 1 }; my @m = gather { die 'y'; take 1 }; say $!.message; CATCH { default { .resume } } }; c;»,
    "y\n";
shows Q«sub g { say $!.^name }; sub c { my @l = gather { die 'x'; take 1 }; g; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«sub c { my @l = gather { die 'x'; take 1 }; for 1..2 { say $!.^name }; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\nX::AdHoc\n";
shows Q«sub d { my @l = gather { die 'x'; take 1 }; CATCH { default { .resume } } }; sub c { d; say $!.^name }; c»,
    "Nil\n";
shows Q«sub c { { my @l = gather { die 'x'; take 1 }; CATCH { default { .resume } } }; say $!.^name }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my @l = gather { die 'x'; take 1 }; $! = Nil; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\n";
shows Q«sub c($n) { my @l = gather { die "x$n"; take 1 }; c($n - 1) if $n; say $!.message; CATCH { default { .resume } } }; c(2);»,
    "x0\nx1\nx2\n";
shows Q«sub c { my $l = gather { die 'x'; take 1 }; say $!.^name; $l[0].so; say $!.^name; CATCH { default { .resume } } }; c;»,
    "Nil\nX::AdHoc\n";
shows Q«my @l = gather { die 'x'; take 1 }; say $!.^name; CATCH { default { .resume } }»,
    "X::AdHoc\n";
shows Q«sub c { my $p := Proxy.new(FETCH => { die 'x'; 5 }, STORE => -> $, $ { die 's' }); $p = 3; say $!.message; CATCH { default { .resume } } }; c;»,
    "s\n";
shows Q«sub c { my $x = (1,2).reduce({ die 'r'; $^a + $^b }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my $x = (3,1).max({ die 'r'; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«class B { method Str { die 'q'; 'z' } }; sub c { say "a{B.new}"; say $!.^name; CATCH { default { .resume } } }; c;»,
    "az\nX::AdHoc\n";
shows Q«subset P of Int where { die 'w'; True }; sub c { my P $x = 3; say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my @l = (1,2).map({ my @g = gather { die 'x'; take 1 }; $_ }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my @l = (1,2).map: *.&{ die 'x' }; say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { "ab".subst(/a/, { die 'x'; 'q' }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
shows Q«sub c { my %h = (1,2).classify({ die 'x'; 'q' }); say $!.^name; CATCH { default { .resume } } }; c;»,
    "X::AdHoc\n";
