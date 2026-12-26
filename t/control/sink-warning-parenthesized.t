use lib 'roast/packages/Test-Helpers/lib';
use Test;
use Test::Util;

# A parenthesized expression in sink context is not reported, whatever it
# holds; only an empty `()` still is, and a comma list without parentheses
# still distributes the sink to each element. Expected values from rakudo
# (found while comparing MCP::Server::Tool::Web's `(@x.map(...), 5);`).

plan 13;

is_run '(5); say "ok"', { :0status, :out("ok\n"), :err('') },
    'a parenthesized constant is silent';
is_run '(1, 2); say "ok"', { :0status, :out("ok\n"), :err('') },
    'a parenthesized list is silent';
is_run '(1 + 2); say "ok"', { :0status, :out("ok\n"), :err('') },
    'a parenthesized operator expression is silent';
is_run 'my @x = 1, 2; (@x.map({ $_ }), 5); say "ok"', { :0status, :out("ok\n"), :err('') },
    'a parenthesized list holding a map and a constant is silent';
is_run '((5)); say "ok"', { :0status, :out("ok\n"), :err('') },
    'nested parentheses are silent';
is_run '()', { :0status, :err(/"Useless use of () in sink context"/) },
    'an empty () still warns';
is_run '(1, 2), 3', { :0status, :err({ .comb('Useless use').elems == 1 && .contains('integer 3') }) },
    'outside the parentheses only the bare element warns';
is_run '1, 2', { :0status, :err(/"Useless use" .* "Useless use"/) },
    'a bare comma list still distributes the sink';

# A parenthesized `when` or `default` does run its block for nothing.
is_run '$_ = 1; (default { 43 }); say "ok"', { :0status, :err(/"Useless use of constant integer 43"/) },
    'the value of a parenthesized default';
is_run '$_ = 1; (when 1 { 42 }); say "ok"', { :0status, :err(/"Useless use of constant integer 42"/) },
    'the value of a parenthesized when';

# A radix conversion is a value as well.
is_run 'my $n = "ff"; :16($n); say "ok"', { :0status, :out("ok\n"), :err(/"Useless use of"/) },
    'a radix conversion of a value';
is_run ':16[1, 2]; say "ok"', { :0status, :out("ok\n"), :err(/"Useless use of"/) },
    'a radix conversion of a list';
is_run 'my $n = "ff"; my $m = :16($n); say $m', { :0status, :out("255\n"), :err('') },
    'one that is used';
