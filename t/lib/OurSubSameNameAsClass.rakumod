# Result's layout: a module whose `our sub Ok` shares its qualified name
# with a class another unit declares.
unit module OurSubSameNameAsClass;
use OurSubSameNameAsClass::Ok;
our sub Ok($value --> OurSubSameNameAsClass::Ok) is export {
    OurSubSameNameAsClass::Ok.new(:$value)
}
