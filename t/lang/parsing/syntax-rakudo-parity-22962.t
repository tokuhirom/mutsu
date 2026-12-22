use Test;

# #22962: constructs rakudo 2026.11 parses that mutsu-syntax rejected, and a
# parser hang on `(react for 1 { })`. Expectations are rakudo's.

plan 22;

is (react for 1 { }), Nil, '(react for 1 { }) parses and is Nil';
lives-ok { EVAL '(FIRST for 1 { })' }, '(FIRST for 1 { }) parses';
throws-like '(1 for 1 { })', Exception, '(1 for 1 { }) is an error, not a hang';

my @c;
my class C { @c.push: 'c' } for 1, 2;
is-deeply @c, ['c', 'c'], 'my class C { } for LIST';
my subset S of Int if 1;
ok 3 ~~ S, 'my subset S of Int if 1';

my $x = do { 1 } for 1;
is $x, 1, 'my $x = do { } for 1 is no do...for';
throws-like 'do { 1 } for 1;', X::Obsolete, 'a statement-initial do { } for 1 still is';

is-deeply (L: do for ^3 { $_ }).List, (0, 1, 2), '(L: do for ...) in term position';

my @seen;
my $n = 0;
repeat -> $v { @seen.push: $v.raku; $n++ } until $n > 1;
is-deeply @seen, ['Mu', 'Bool::False'], 'repeat -> $x { } until COND';
my $runs = 0;
repeat -> { $runs++ } while 0;
is $runs, 1, 'repeat -> { } while COND';

grammar G {
    proto token tok {*}
    token tok:sym("a" ~ "b") { <sym> }
    token tok:sym["cd"] { <sym> }
}
is ~G.parse('ab', :rule<tok>), 'ab', 'token tok:sym("a" ~ "b")';
is ~G.parse('cd', :rule<tok>), 'cd', 'token tok:sym["cd"]';

my @z;
@z[] = 1, 2;
is-deeply @z, [1, 2], '@a[] = LIST';
my %h;
%h{} = a => 1;
is-deeply %h, {a => 1}, '%h{} = LIST';

my &f = *.pred;
is (&f o= &f)(5), 3, '(&f o= &f)';
my &g = *.pred;
&g ∘= &g;
is g(5), 3, '&g ∘= &g';

sub infix:<pw>($a, $b, :$mod = 0) { $a ** $b + $mod }
is (2 Rpw 3 :mod(1)), 10, 'an adverb on an R-metaop over a user infix';
throws-like 'my $b = 3 %% 1 :flag;', Exception, '3 %% 1 :flag parses, then dies on the named argument';
throws-like 'my $b = 2 R+ 3 :flag;', Exception, '2 R+ 3 :flag parses, then dies on the named argument';

sub infix:<same-as>($a, $b) is equiv(&infix:<==>) { $a == $b }
is (1 !same-as 2), True, 'the negate metaoperator over a declared infix';

lives-ok { EVAL '(FIRST my $y = 5)' }, 'FIRST STATEMENT as a term';
is-deeply (EVAL 'sub s { (PRE { 1 }) }; s()'), Nil, 'PRE { } as a term';
