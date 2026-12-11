sub tagged is export(:tagged) { 'tagged' }
sub ordinary is export { 'ordinary' }
sub EXPORT(*@pos, *%named) {
    Map.new: '&export-args' => sub { "{@pos.raku} {%named.raku}" }
}
