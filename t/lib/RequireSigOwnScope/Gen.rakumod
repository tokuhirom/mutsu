# A constructor constraining its parameter to the GLOBAL `Style`
# (Terminal::Table::Generator, #20534).
use RequireSigOwnScope::Style;
class Gen is export { has $.s; method new(Style :$style! is copy) { self.bless(s => $style) } }
