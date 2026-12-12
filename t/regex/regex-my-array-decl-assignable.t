use Test;

# `:my @a = LIST` inside a regex is an Array assignment: a code block of the
# regex can assign its elements, even when LIST is the lazy `.list` of a
# `.map` (Cro's route matcher: `:my @segs = $req.path-segments; ... .=Int with
# @segs[3]`, #21063). Expected answers are rakudo 2026.11's.

plan 3;

my $req = class {
    method path-segments { "product/1.4/reviews/21".split('/').map(*.Str).list }
}.new;

my $r1 = regex {
    ^ :my @segs = $req.path-segments;
    '/product/' <-[/]>+: '/reviews/' \d+
    { .=Int with @segs[3] } { make @segs }
    $
};
is-deeply ("/product/1.4/reviews/21" ~~ $r1).ast, ["product", "1.4", "reviews", 21],
    'an element of a :my array is assignable in a code block';

my $r2 = regex { ^ :my @a = (1, 2).map(* * 10).list; x { @a[0] = 7 } { make @a } $ };
is-deeply ("x" ~~ $r2).ast, [7, 20], ':my @a from a lazy .map List is an Array';

my $r3 = regex { ^ :my %h = (a => 1,); x { %h<b> = 2 } { make %h } $ };
is-deeply ("x" ~~ $r3).ast, {a => 1, b => 2}, ':my %h is a Hash';
