use lib $?FILE.IO.parent(2).add('lib').Str;
use Test;

# `OUR::A::B::` is the stash of `A::B` under the running package, in a module
# as in a program; it read as empty inside a module (`_`'s `sub EXPORT` reads
# `OUR::EXPORT::ALL::.pairs` to answer selective imports). Checked against
# rakudo.

use OurNestedStashModule <&ours-foo>;
use OurNestedStashModule <&module-reads-our-stashes>;

plan 5;

my ($keys, $defined, $nested) = module-reads-our-stashes();
is $keys, '&module-reads-our-stashes,&ours-foo', 'OUR::EXPORT::ALL:: lists the export package in a module';
ok $defined, 'OUR::EXPORT::ALL::<&name> reads its entry';
is $nested, '$x', 'OUR::A::B:: reads a nested package in a module';
is ours-foo(), 42, "a selective import answered from OUR::EXPORT::ALL:: works";

package P { package Q { our $y = 2 } }
is OUR::P::Q::.keys.join(','), '$y', 'OUR::A::B:: in a program';
