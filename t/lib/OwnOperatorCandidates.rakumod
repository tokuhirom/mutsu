unit module OwnOperatorCandidates;
multi infix:<zop>(Int $a, Int $b) is export { "module $a $b" }
multi prefix:<zpre>(Int $a) is export { "mpre $a" }
multi postfix:<zpost>(Int $a) is export { "mpost $a" }
