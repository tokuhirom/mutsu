unit module ConstantsOfAnotherBody; use MONKEY-SEE-NO-EVAL;
module Without { our sub evaluated { (try EVAL("KV")) // "none" } }
module With { use DefaultsBesideConstantsTerm; our sub plain { KV }; our sub evaluated { EVAL("KV") } }
