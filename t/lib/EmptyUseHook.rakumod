unit module EmptyUseHook;

say 'EmptyUseHook loaded';
sub EXPORT() { say 'EmptyUseHook EXPORT ran'; Map.new }
