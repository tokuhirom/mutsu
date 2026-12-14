unit module EnumFromLazyList;
# The value list is a lazy Seq: a `.map` over a range.
sub gen { (^3).map({ "Efl" ~ ('A'..'C')[$_] }) }
enum EflColor is export (gen());
