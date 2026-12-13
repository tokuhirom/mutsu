use Test;

# `class A::A { }; use A::Mod;` where `unit module A::Mod` declares a bare
# `class Item`: the importer's `A` still names the package `A`, and
# `A::Mod` resolves. mutsu used to publish `A` as `A::A` on the load and
# rewrite `A::Mod` to `A::A::Mod`, `A::A::A::Mod`, ... until memory ran out
# (Terminal::Widgets' `class Terminal::Widgets::Terminal`, #21581).
# Expected answers are rakudo 2026.11's.

plan 4;

use lib 't/lib';
class SelfHead::SelfHead { }
use SelfHead::Mod;

is SelfHead.^name, 'SelfHead', 'the head still names the package';
is SelfHead::Mod.^name, 'SelfHead::Mod', 'the module resolves';
is SelfHead::Mod::Item.new.kind, 'item', 'the module class resolves';
constant M = SelfHead::Mod;
is M::Item.^name, 'SelfHead::Mod::Item', 'a constant alias of the module';
