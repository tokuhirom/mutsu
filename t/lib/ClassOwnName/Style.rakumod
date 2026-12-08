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
class Line is export { has $.w; method width() { $!w } }
class Style::Line {
    has $.line;
    sub make-line($w) { Line.new(:$w) }
    method new(*%args) { self.bless(line => make-line(%args<w>)) }
}
sub style-line-width() is export { Style::Line.new(w => 4).line.width }
