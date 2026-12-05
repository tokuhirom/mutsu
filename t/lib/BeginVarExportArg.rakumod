sub EXPORT($name) {
    say "EXPORT $name";
    Map.new: '&selected' => sub { $name }
}
