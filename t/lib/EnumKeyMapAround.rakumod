use EnumKeyMap;
use MapTypeUser;
use MapTypeHook;
class EnumKeyMapAround { method all { (map-of-b(), map-at-load(), $map-name, hooked(), Map.raku).join("|") } }
