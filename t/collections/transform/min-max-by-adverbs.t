use Test;

# `.min`, `.max` and `.minmax` over the shapes the VM's former name-matching
# interceptor answered, now answered by the method-table rows alone
# (ADR-11276 §9.204): a `:by` block, WhateverCode or routine, given
# positionally or as `:by`, with the `:k`/`:v`/`:kv`/`:p` adverbs.

plan 18;

my @a = 3, -7, 5, 1;
is @a.min, -7, 'min';
is @a.max, 5, 'max';
is @a.minmax, -7..5, 'minmax';
is @a.min(*.abs), 1, 'min with a positional WhateverCode';
is @a.max(:by(*.abs)), -7, 'max with :by';
is @a.max(by => { -$_ }), -7, 'max with a by pair';
is @a.min({ $^a <=> $^b }), -7, 'min with a comparator block';
is @a.minmax(*.abs), 1..-7, 'minmax with a mapper';
is @a.min(:k), 1, 'min :k';
is-deeply @a.min(:kv), (1, -7), 'min :kv';
is-deeply @a.max(:p), (2 => 5,), 'max :p';
is-deeply @a.min(*.abs, :k), (3,), 'a positional :by block keeps the :k adverb';
is-deeply @a.max(*.abs, :p), (1 => -7,), 'a positional :by block keeps the :p adverb';

my @w = <apple fig banana>;
sub by-chars($s) { $s.chars }
is @w.max(&by-chars), 'banana', 'max with a routine';
is @w.min(&chars), 'fig', 'min with a core routine';

class C is Array {}
my $c = C.new(5, 1, 3);
is $c.minmax, 1..5, 'minmax of an Array subclass';

is-deeply ().min, Inf, 'min of an empty list';
is-deeply ().max, -Inf, 'max of an empty list';
