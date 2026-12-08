# A package-less module file exporting an enum under a compound name and a
# class of its head's name (Terminal::Table::Style, #20523).
enum Style::Default is export <ASCII SINGLE>;
class Style is export { method default(:$style) { "d:$style" } }
