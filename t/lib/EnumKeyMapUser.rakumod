unit module EnumKeyMapUser;
use EnumKeyMap;
our sub key-of-map is export { Map.raku }
class KeyUser is export { method key { Map.raku } }
our $key-at-load is export = Map.raku;
