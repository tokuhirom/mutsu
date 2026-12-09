unit package RetMod::Dec;

my class Decibel {
    has $.y;
}

multi sub postfix:<dB>(Numeric $val --> Decibel) is export { Decibel.new: y => $val / 10 }

multi sub make-dec(Int $x --> Decibel) is export { Decibel.new(y => $x) }

multi sub make-dec(Str $x --> Decibel:D) is export { Decibel.new(y => +$x) }

sub only-dec(--> Decibel) is export { Decibel.new(y => 7) }

multi sub wrong(--> Decibel) is export { 42 }
