# A `DECLARE`d class declarator whose HOW keeps what its `compose` computed
# in its own attribute (the shape of Qwiratry's `transformer` declarator).
class KeepStateHOW is Metamodel::ClassHOW {
    has @!stash;
    method stash(Mu \type) { @!stash.List }
    method compose(Mu \type) {
        callsame;
        @!stash = 'a', 'b';
        type
    }
}
my package EXPORTHOW { package DECLARE { constant keepstate = KeepStateHOW; } }
