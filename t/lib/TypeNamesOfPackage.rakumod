unit module TypeNamesOfPackage;
# Every type here has a namesake in t/modules/module-type-name-beside-program-type.t.

role Mark { method who { 'module role' } }
class Item { method who { 'module class' } }
my class Hidden { method who { 'module my class' } }
subset Small of Int where * < 10;
enum Mode <Fast Slow>;
class Oops is Exception { method message { 'module exception' } }

class Holder {
    has Item $.typed .= new;
    has Item $.assigned = Item.new;
    has Item $.bare;
}
class Marked does Mark { }
class Keeper { has Hidden $.kept; method takes(Hidden $h) { $h.who } }

our sub bare-class        { Item.new.who }
our sub bare-my-class     { Hidden.new.who }
our sub class-name        { Item.^name }
our sub matches           { 5 ~~ Small, 50 ~~ Small }
our sub enum-type         { Fast ~~ Mode }
our sub interpolated      { "{Item.new.who}" }
our sub anonymous-does    { (class :: does Mark { }).new.who }
our sub anonymous-is      { (class :: is Item { }).new.who }
our sub inner-class-does  { my class Inner does Mark { }; Inner.new.who }
our sub inner-class-is    { my class Inner is Item { }; Inner.new.who }
our sub inner-role-does   { (role :: does Mark { }).new.who }
our sub mixed-in          { (5 but Mark).who }
our sub inner-subset      { my subset Any-Item of Item; Item.new ~~ Any-Item }
our sub attributes        { my $h = Holder.new; $h.typed.who, $h.assigned.who, $h.bare.^name }
our sub declared-does     { Marked.new.who }
our sub typed-variable    { my Item $i .= new; $i.who }
our sub parameter         { (sub (Item $i) { $i.who })(Item.new) }
our sub handled           { try { Oops.new.throw; CATCH { when Oops { return 'caught' }; default { return 'missed' } } } }
our sub smartmatched      { given Item.new { when Item { 'yes' }; default { 'no' } } }
our sub my-class-attribute { Keeper.new.kept.^name, Keeper.new(kept => Hidden.new).kept.who }
our sub my-class-argument  { Keeper.new.takes(Hidden.new) }
our sub my-class-variable  { my Hidden $h = Hidden.new; my Hidden @h = Hidden.new, Hidden.new; $h.who, @h.elems }
our sub my-class-parameter { (sub (Hidden:D $h) { $h.who })(Hidden.new) }
