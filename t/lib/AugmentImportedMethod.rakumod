use MONKEY-TYPING;
use AugmentImportedHelper;

augment class Hash {
    method imported-helper($value) { augment-imported-helper($value) }
}
