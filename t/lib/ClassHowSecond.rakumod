my class HOWSecond is Metamodel::ClassHOW {
    method compose(Mu $obj) { @*COMPOSED.push('Second'); callsame }
}
my module EXPORTHOW { }
EXPORTHOW.WHO.<class> = HOWSecond;
