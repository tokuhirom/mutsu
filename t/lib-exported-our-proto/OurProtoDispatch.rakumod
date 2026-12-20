unit module OurProtoDispatch;

our proto kind(|) is export {*}
multi kind(Int $x) { "int:" ~ callsame() }
multi kind(Numeric $x) { "num" }

our proto bump($x is rw) is export {*}
multi bump(Int $x is rw) { $x++ }

our proto tag($x is rw) is export {*}
multi tag(Int $x is rw) { $x++ }
multi tag(Str $x is rw) { $x ~= "!" }

our proto chain($x is rw) is export {*}
multi chain(Int $x is rw) { $x += 10; nextsame }
multi chain($x is rw) { $x += 1 }
