use Test;

# The dynamic control-flow routines are code objects with rakudo's signatures
# (ADR-20164, #20164). Called through `&name`, each acts on its caller's
# supply, frame, match or multi dispatch, as the direct call does.

plan 15;

my %sig =
    emit       => ':(Mu \value --> Nil)',
    callframe  => ':(Int:D $level = 0)',
    make       => ':(Mu \made)',
    callsame   => ':()',
    callwith   => ':(|c)',
    nextcallee => ':()',
    lastcall   => ':( --> Bool::True)';
for %sig.sort -> $p {
    is ::("&{$p.key}").signature.raku, $p.value, "&{$p.key} has rakudo's signature";
}

my @got;
my &e = &emit;
supply { e(1); e(2) }.tap({ @got.push($_) });
is-deeply @got, [1, 2], '&emit emits into the caller\'s supply';

my &cf = &callframe;
sub where-am-i { cf(0).code.name }
is where-am-i(), 'where-am-i', "&callframe(0) is the caller's frame";

my &m = &make;
'abc' ~~ /b/;
m(42);
is $/.made, 42, "&make sets the caller's match";

multi f(Int $x) { 'int:' ~ &callsame() }
multi f(Any $x) { "any($x)" }
is f(1), 'int:any(1)', '&callsame() calls the next candidate';

multi g(Int $x) { my &cw = &callwith; 'int:' ~ cw('w') }
multi g(Any $x) { "any($x)" }
is g(1), 'int:any(w)', '&callwith through a variable';

multi h(Int $x) { my &n = &nextcallee; my &next = n(); 'int:' ~ next($x) }
multi h(Any $x) { "any($x)" }
is h(1), 'int:any(1)', '&nextcallee hands out the next candidate';

multi k(Int $x) { &lastcall(); 'int:' ~ (callsame() // 'none') }
multi k(Any $x) { "any($x)" }
is k(1), 'int:none', '&lastcall ends the dispatch chain';

multi s(Int $x) { $x > 2 ?? $x !! &samewith($x + 1) }
is s(0), 3, '&samewith(...) still re-dispatches the caller';
