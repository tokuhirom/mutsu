# Fixture for t/modules/import-export/imported-multi-family-bareword-call.t:
# a role in another module calls the imported families from its methods,
# where their names do not reach the candidates (the dispatcher's own
# captured-candidate dispatch).
use ImportedMultiFamilyCall;

role ImportedMultiFamilyCaller is export {
    method via-ins(\h, $n, *@rest, *%n) { ins h, $n, |@rest, |%n }
    method via-nat(\h, $n, *%n) { nat h, $n, |%n }
}
