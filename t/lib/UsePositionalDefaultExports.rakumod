sub ordinary-value is export { 'default' }
sub mandatory-value is export(:MANDATORY) { 'mandatory' }
sub tagged-value is export(:tagged) { 'tagged' }

sub EXPORT(*@words) {
    Map.new('&hook-value' => sub { @words.join('/') })
}
