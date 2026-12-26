# A slang whose statement modifiers are not ASCII words.
use experimental :rakuast;
my role Words {
    token modifier-if { ако }
    token modifier-for { за }
    token block-if { ако }
    token modifier-with { с }
}
my sub EXPORT { $*LANG.define_slang("MAIN", $*LANG.slang_grammar("MAIN").^mixin(Words)); BEGIN Map.new }
