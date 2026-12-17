# A flattened `given` ladder whose clauses call user code (ADR-22515 D4): a
# callee's `succeed` ends the `given` with its value, and a callee's `proceed`
# moves on to the next clause, as the compound `Given` does.
use Test;

plan 16;

sub p($x) { proceed }
sub s($v) { succeed $v }
sub m($x) { $x > 2 }
sub n($x) { $x * 2 }
sub r($x) { given $x { when 9 { proceed }; default { "r-default" } } }

{ my @o; given 1 { when 1 { p(0); @o.push("no") }; when Int { @o.push("second") }; default { @o.push("d") } }; is @o.join(","), "second", 'callee proceed moves to the next clause' }
{ my $v = do given 1 { when 1 { s(42); "no" }; default { "d" } }; is $v, 42, 'callee succeed gives the given its value' }
{ my @o; given 2 { when 1 { @o.push(n(1)) }; when 2 { @o.push(n(2) + 1) }; default { @o.push("d") } }; is @o.join(","), "5", 'a plain call in a clause' }
{ my @o; given 6 { when 1 { @o.push("one") }; when m($_) { s("big"); @o.push("x") }; default { @o.push("d") } }; is @o.join(","), "", 'a computed matcher, then a callee succeed' }
{ my @o; given 1 { when 1 { my $r = do given 2 { when 2 { p(1); "in" }; default { "inner-d" } }; @o.push("outer:$r") }; default { @o.push("od") } }; is @o.join(","), "outer:inner-d", 'proceed lands on the innermost ladder' }
{ my @o; given 1 { when 1 { given 2 { when 2 { s("deep") }; default { @o.push("z") } }; @o.push("after") }; default { @o.push("od") } }; is @o.join(","), "after", 'succeed ends only the innermost given' }
{ my @o; given 1 { when 1 { @o.push(1 + p(1)) }; when 1 { @o.push("two") }; default { @o.push("d") } }; is @o.join(","), "two", 'proceed from mid-expression drops the partial operands' }
{ my @o; given 3 { when 1 { @o.push("one") }; when Int { s(7); @o.push("x") }; default { @o.push("d") } }; is @o.join(","), "", 'a type matcher' }
{ my @o; given "x1" { when "x1" { if True { p(1) }; @o.push("no") }; when Str { @o.push("str") }; default { @o.push("d") } }; is @o.join(","), "str", 'proceed from a nested block' }
{ my @o; given 2 { when 2 { @o.push(r(9) ~ "!") }; default { @o.push("d") } }; is @o.join(","), "r-default!", "a callee's own given keeps its proceed" }
{ my @o; given 1 { when 1 { @o.push("a"); p(2) }; default { @o.push("dflt") } }; is @o.join(","), "a,dflt", 'proceed into the default' }
{ my @o; given 2 { when Int { my $x = 5; @o.push(n($x)); p(3) }; when * > 1 { @o.push("gt1") }; default { @o.push("d") } }; is @o.join(","), "10,gt1", 'a clause with its own declaration' }
{ my @o; for 1..3 -> $k { given $k { when 2 { p(0) }; when Int { @o.push($k) }; default { } } }; is @o.join(","), "1,2,3", 'in a loop' }
sub t($k) { given $k { when 1 { s("sub-s") }; when 2 { p(0); "np" }; default { "sub-d" } } }
is t(1), "sub-s", 'succeed in a routine body';
is t(2), "sub-d", 'proceed in a routine body';
{ my $c = 0; for ^300 -> $k { given $k % 3 { when 0 { $c += n(1) }; when 1 { p(0) }; default { $c++ } } }; is $c, 400, 'a hot loop' }
