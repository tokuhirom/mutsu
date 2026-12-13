# A module (no package declaration) that fills `EXPORT::ALL` at run time and
# reads it back through `OUR::EXPORT::ALL::`, the way `_`'s `sub EXPORT` does.
sub ours-foo { 42 }
package EXPORT::ALL { OUR::<&ours-foo> := &ours-foo }
package OurP { package OurQ { our $x = 1 } }
sub module-reads-our-stashes() {
    (OUR::EXPORT::ALL::.keys.sort.join(','),
     OUR::EXPORT::ALL::<&ours-foo>.defined,
     OUR::OurP::OurQ::.keys.sort.join(','))
}
package EXPORT::ALL { OUR::<&module-reads-our-stashes> := &module-reads-our-stashes }
sub EXPORT(*@wanted) { %( |OUR::EXPORT::ALL::.pairs ).Map }
