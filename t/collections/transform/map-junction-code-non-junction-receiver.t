use Test;

# A junction of Callables does not bind `.map`'s `&code`; only a junction
# receiver threads it. Any other receiver refuses it with X::Cannot::Map,
# which carries rakudo's suggestion (#21223).

plan 8;

throws-like { (1, 2).map(any(* + 1, * + 2)) }, X::Cannot::Map,
    what => 'List',
    'a List receiver refuses a junction of Callables';
throws-like { 5.map(all(* + 1, * - 1)) }, X::Cannot::Map,
    what => 'Int',
    'an Int receiver refuses it too';

try (1, 2).map(any(* + 1, * + 2));
is $!.message,
    "Cannot map a List using 'any(* + 1, * + 2)'\nDid a * (Whatever) get absorbed by a list?",
    'the message names the junction and adds the suggestion';
is $!.suggestion, 'Did a * (Whatever) get absorbed by a list?', 'the suggestion attribute';

try (1, 2, 3).map(42);
like $!.message, /'Did a * (Whatever) get absorbed by a list?'/,
    'a plain non-Callable gets the suggestion too';

is-deeply (1 | 2).map(any(* + 1, * + 2)).raku, any(any((2,).Seq, (3,).Seq), any((3,).Seq, (4,).Seq)).raku,
    'a junction receiver still threads the code junction';
is-deeply map(any(* + 1, * + 2), 1, 2).raku, any((2, 3).Seq, (3, 4).Seq).raku,
    'the sub form still autothreads';

my $j = 1 | 2;
is (1, 2).map({ $_ + $j }).raku, '(any(2, 3), any(3, 4)).Seq', 'a junction inside the block is a value';
