# A package-less module file whose class names itself in its methods
# (Terminal::Table::Style, #20529).
enum Style::Default is export <<:NONE('none') :ASCII('ascii')>>;
class Style is export {
    has $.x;
    method default(:$style = Style::Default::ASCII) {
        given $style {
            when Style::Default::NONE { Style.new(x => 1) }
            default { Style.new(x => 2) }
        }
    }
    method own-name() { Style.^name }
}
