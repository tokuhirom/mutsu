use Test;

plan 6;

# A lexical class is bound for the whole scope that declares it, at compile
# time, so `::("C")` finds it before its declaration statement is reached,
# in every entry of the routine (#22010).

my @seen;
my $first = True;
sub f($x) {
    my $r = $first ?? 'none' !! ::('C').m;
    $first = False;
    my class C { my $y = $x * 10; method m { "$x/$y" } };
    @seen.push: $r, C.m;
}
f(1);
f(2);
is @seen.join(','), 'none,1/10,1/10,2/20', 'a later entry finds the class before its declaration';

sub g { my $r = ::('D').^name; my class D { }; $r }
is g(), 'D', 'the first entry finds it too';

sub h { my class E { }; 1 }
h();
ok ::('E') ~~ Failure, 'the lexical class is not visible outside its routine';
ok ::('NoSuchLexicalClass') ~~ Failure, 'an unknown name is still no symbol';

sub k { { my class F { } }; ::('F') ~~ Failure }
ok k(), 'a class declared in a nested block is not visible after it';

my class G is Array { method ^parameterize(Mu:U \arr, Mu \of) { arr } }
my G[Int] $typed = G.new(1, 2);
is $typed.elems, 2, 'a typed declaration of a parameterized lexical class still resolves';
