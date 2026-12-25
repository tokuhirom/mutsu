unit module TermStashRoutines;

our proto term:<seven>(|) {*}
multi term:<seven> { 7 }

our proto term:<&_>(|) {*}
multi term:<&_> { callframe(1).code }
