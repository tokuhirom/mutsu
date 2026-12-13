# A grouped declaration counts as a declaration next to a nested placeholder

`{ my ($a) = 1; my &i = { $^a }; say $a }` died with "Variable '$a' is not declared". The check that rejects a bare `$a` whose only declaration is a nested block's `$^a` asked whether the block declares `$a`, and that question looked only at plain declarations, not at the statement group a grouped `my ($a, $b) = ...` now compiles to. It looks into the group too. Math::NIntegrate's `t/08-strategy-integration.rakutest` passes again (#21667).
