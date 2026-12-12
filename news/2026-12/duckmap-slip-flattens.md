# `duckmap` flattens a Slip the block returns

`duckmap` builds its result the way `map` does, so a Slip the block returns flattens into the list: `[[0,1],[2,3]].duckmap(-> $x { |$x })` is `[0, 1, 2, 3]`. mutsu kept each Slip as one element.

ENIGMA::Machine finds duplicate plugboard connections with `bag(@pairs.duckmap(|*)) (-) set(@pairs.duckmap(|*))`, which was always empty, so duplicate pairs were accepted. Its `t/plugboard.t` now passes, as on rakudo (#21261).
