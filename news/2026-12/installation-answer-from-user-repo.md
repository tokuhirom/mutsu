# A user repository can answer with a unit an Installation repository loaded

A user `CompUnit::Repository` whose `need` delegates to an off-chain
`CompUnit::Repository::Installation` (`$inst.need($spec)`) used to be refused
with "answered `need` ... with a CompUnit mutsu cannot import from yet". An
Installation repository's `need` now loads the unit the ordinary way, as a
FileSystem repository's does, so the module counts as loaded. The request
that asked for it reveals the types the load kept hidden, as rakudo's
`require` merges the unit's GLOBALish, and then imports from it:
`require M <&f>` works through such a repository (#21291).
