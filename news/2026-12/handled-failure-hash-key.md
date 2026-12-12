# A handled Failure is a plain hash key

`%h{$k}` and `%h{$k}:exists` with a Failure key that was already handled
(tested in boolean context) rethrew its exception. On rakudo a handled
Failure's `.Str` is its message, so the subscript just misses; mutsu now
keys by that string too. An unhandled Failure key still throws.

Getopt::Subcommands' `RUN-MAIN` (`my $command = @*ARGS.shift; ...
%commands{$command}`) now reports its own "No command given" (#21111).
