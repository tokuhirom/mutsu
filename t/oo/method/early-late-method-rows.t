use v6.e.PREVIEW;
use Test;
use experimental :pack;

# ADR-11276 §9.246: the late rows the by-name dispatch walks the receiver's MRO
# for ahead of its own arms are named by a row flag, not a list of names. Each
# is reached by a direct call and by a dynamic name alike.

plan 14;

enum Colour <Red Green>;
my $j = any(1, 2);

my $m = 'enums';
is-deeply Colour."$m"(), Colour.enums, 'Enumeration.enums through a dynamic name';
is Colour.enums.elems, 2, '... answers the enum pairs';

$m = 'encode';
is "ab"."$m"().elems, 2, 'Cool.encode through a dynamic name';

$m = 'unpack';
is Blob.new(1, 2)."$m"("C*").elems, 2, 'Blob.unpack through a dynamic name';

$m = 'THREAD';
my @seen;
$j."$m"({ @seen.push($_) });
is-deeply @seen.sort.List, (1, 2), 'Junction.THREAD through a dynamic name';

$m = 'snip';
is-deeply (1, 2, 3, 1)."$m"(* < 2).map(*.List).List, ((1,), (2, 3, 1)),
    'Any.snip (6.e) through a dynamic name';

$m = 'nomark';
is "été"."$m"(), "ete", 'Str.nomark (6.e) through a dynamic name';

$m = 'head';
is-deeply (1, 2, 3)."$m"(2).List, (1, 2), 'Any.head through a dynamic name';

$m = 'tail';
is-deeply (1, 2, 3)."$m"(2).List, (2, 3), 'Any.tail through a dynamic name';

$m = 'fmt';
is (1, 2)."$m"("<%d>"), '<1> <2>', 'fmt through a dynamic name';

class P { has $.x = 1 }
$m = 'Capture';
is P.new."$m"()<x>, 1, 'Mu.Capture of an instance through a dynamic name';

class Q { method head { 'own head' } }
is Q.new.head, 'own head', 'a class method named like an early row wins';

# Names without an early row keep the cascade's answer.
is (1, 2).gist, '(1 2)', 'gist is not walked early';
$m = 'say';
lives-ok { my $*OUT = class { method print(*@) {} }.new; 42."$m"() },
    'say with no arguments is not walked early';
