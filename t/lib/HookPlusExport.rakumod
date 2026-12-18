class HookPt is export { has $.v }

# The `+` candidate reaches the importer only through `sub EXPORT`'s map.
module HookPlusInner {
    multi infix:<+>(HookPt $a, HookPt $b) is export { HookPt.new(v => $a.v + $b.v) }
}

sub EXPORT { %( HookPlusInner::EXPORT::ALL::, 'HookPt' => HookPt ) }
