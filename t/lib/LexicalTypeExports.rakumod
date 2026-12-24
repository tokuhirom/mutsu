my class Zork is export { method who { "zork" } }
my class Range is export { method who { "range" } }
my role Hums is export { method hum { "hum" } }
my class Tagged is export(:extra) { method who { "tagged" } }
sub zork-of-module is export { Zork.new.who ~ "/" ~ Range.new.who }
