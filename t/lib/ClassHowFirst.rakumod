my class HOWFirst is Metamodel::ClassHOW {
    method compose(Mu $obj) { @*COMPOSED.push('First'); callsame }
}
my module EXPORTHOW { }
EXPORTHOW.WHO.<class> = HOWFirst;
