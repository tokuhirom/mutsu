use Test;

# https://github.com/tokuhirom/mutsu/issues/24015
# A routine of the setting is a dispatcher and `.raku` spells it as its proto.

plan 11;

is &say.raku, 'proto sub say (|) {*}', '&say';
is &abs.raku, 'proto sub abs ($, *%) {*}', '&abs';
is &infix:<+>.raku, 'proto sub infix:<+> ($?, $?, *%) {*}', '&infix:<+>';
ok &say.is_dispatcher, '&say is a dispatcher';

# A few of them are only subs.
like &callsame.raku, /^ 'sub callsame { #`(Sub|' \d+ ') ... }' $/, '&callsame';
like &make.raku, /^ 'sub make (Mu \\made) { #`(Sub|' \d+ ') ... }' $/, '&make';
nok &callsame.is_dispatcher, '&callsame is no dispatcher';

# `Mu.perl` is deprecated in favour of `raku`; a class's own `perl` is not.
class Own { method perl { 'own' } }
is Own.new.perl, 'own', 'a class can declare a perl of its own';
nok Deprecation.report, 'which is not reported';

is 3.perl, '3', 'Mu.perl answers raku';
like Deprecation.report, /'Method perl (from Mu) seen at:' .* 'Please use raku instead.'/,
    'and is reported as deprecated';
