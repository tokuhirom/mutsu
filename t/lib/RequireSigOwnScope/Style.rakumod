# A package-less module file with a GLOBAL, non-exported `class Style`
# (Terminal::Table::Style, #20534).
class Style { has $.x; method default() { Style.new(x => 1) } }
