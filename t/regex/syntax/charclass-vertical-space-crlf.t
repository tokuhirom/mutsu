use v6;
use Test;

# CR LF is one character. `\v` matches it; a class that lists `\v` does not.

plan 9;

ok  "\r\n" ~~ / ^ \v $ /, '\v';
nok "\r\n" ~~ / ^ <[\v]> $ /, '<[\v]>';
nok "\r\n" ~~ / ^ <+[\v]> $ /, '<+[\v]>';
nok "\r\n" ~~ / ^ <[\v x]> $ /, '<[\v x]>';
ok  "\r\n" ~~ / ^ <-[\v]> $ /, '<-[\v]>';
ok  "\r\n" ~~ / ^ <[\V]> $ /, '<[\V]>';
ok  "\n" ~~ / ^ <[\v]> $ /, 'a newline';
ok  "\r\n" ~~ / ^ <[\n]> $ /, '<[\n]>';
ok  "\r\n" ~~ / ^ <[\s]> $ /, '<[\s]>';
