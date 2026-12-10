unit module ImportedCombos;

proto combinations(@items, $count?) is export { * }
multi sub combinations(@items, $count) is export { "mine $count" }
multi sub combinations(@items) is export { "mine all" }

proto pick(|) is export { * }
multi sub pick(Str $s) is export { "picked $s" }
