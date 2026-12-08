# A package-less module file whose constructor constrains a parameter to the
# imported `Style` (Terminal::Table::Generator, #20529).
use ClassOwnName::Style;
class Gen is export { has $.s; method new(Style :$style!) { self.bless(s => $style) } }
