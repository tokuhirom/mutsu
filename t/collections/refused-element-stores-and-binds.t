use Test;

# An element store or bind that a typed container refuses names the variable
# the container was declared as, or the method that would have bound. #23307

plan 19;

sub refused(&code, Str $message, Str $what) {
    my $got = 'no exception';
    { code(); CATCH { default { $got = .message.lines.head } } }
    is $got, $message, $what;
}

my constant STR = 'expected Int but got Str ("x")';

refused { my $a = Array[Int].new(1); $a[0] = "x" },
    "Type check failed in assignment; {STR}", 'a typed array in an untyped scalar';
refused { my Int @a; my $b = @a; $b[0] = "x" },
    "Type check failed for an element of \@a; {STR}", 'through another name';
refused { my Int %a; my $b = %a; $b<x> = "x" },
    "Type check failed for an element of \%a; {STR}", '... of a hash';
refused { sub f(@x) { @x[0] = "x" }; my Int @a; f(@a) },
    "Type check failed for an element of \@a; {STR}", 'through a parameter';
refused { my Int %g; my %h = a => %g; %h<a><b> = "x" },
    "Type check failed for an element of \%g; {STR}", 'a nested hash';

class C { has Int @.a is rw; has Int %.h is rw }
refused { C.new.a[0] = "x" }, "Type check failed for an element of \@!a; {STR}", 'an attribute element';
refused { my $c = C.new; $c.a = "x", 1 }, "Type check failed for an element of \@!a; {STR}", 'an array attribute';
refused { my $c = C.new; $c.h = x => "x" }, "Type check failed for an element of \%!h; {STR}", 'a hash attribute';

my constant BIND = 'none of these signatures matches:';
refused { my Int @a = 1, 2; @a[1] := "x" },
    "Cannot resolve caller BIND-POS(Array[Int]:D: Int:D, Str:D); {BIND}", 'an array bind';
refused { my Int @a; @a[0] := Nil },
    "Cannot resolve caller BIND-POS(Array[Int]:D: Int:D, Nil:U); {BIND}", '... of Nil';
refused { my %h = a => Array[Int].new(1); %h<a>[1] := "x" },
    "Cannot resolve caller BIND-POS(Array[Int]:D: Int:D, Str:D); {BIND}", '... of a nested array';
refused { my Int %h; %h<a> := "x" },
    "Type check failed in binding to parameter 'value'; {STR}", 'a hash bind';

{
    my Int @a;
    my $y = 3;
    @a[0] := $y;
    $y = 4;
    is @a[0], 4, 'a bind of an accepted value stays bound';
}

my constant MU = 'none of these signatures matches:';
refused { my $t = Mu; $t[0].push(1) },
    "Cannot resolve caller postcircumfix:<[ ]>((Mu), 0); {MU}", 'Mu has no positional subscript';
refused { my $t = Mu; $t<a>.push(1) },
    "Cannot resolve caller postcircumfix:<\{ }>(Mu:U, Str:D); {MU}", '... and no associative one';
refused { my Mu $t; $t[0].defined },
    "Cannot resolve caller postcircumfix:<[ ]>((Mu), 0); {MU}", '... nor has a read';

{ my %h = a => 1; dies-ok { %h<a><b> = 3 }, 'a value is not replaced by a hash'; is %h<a>, 1, '... and stays' }
{ my Int %h; dies-ok { %h<a>[0] = 3 }, 'an Int element does not become an array' }
