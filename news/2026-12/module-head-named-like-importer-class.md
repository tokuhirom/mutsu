# Loading a module no longer publishes its head under an importer's same-named class

`class A::A { }; use A::Mod;`, where `unit module A::Mod` declares a bare `class Item`, made the importer's bare `A` name `A::A`. Every later `A::...` was then rewritten to `A::A::...`, and the rewrite applied to its own result again, so `say A::Mod` ran out of memory.

A type the compiler qualifies with the module's own package (`Item` becomes `A::Mod::Item`) went through the step that publishes the head of a compound name written in a module (`Opt` for `class Opt::Flag`, #20505). Resolving that head `A` inside the module found `A::A`, and the module published it. That step now skips a name already under the module's own package.

Terminal::Widgets declares `class Terminal::Widgets::Terminal`, so `Terminal::Widgets::Simple` and `Simple::StandardWidgets` failed to load. Its `t/00-use.rakutest` passes again (#21581).
