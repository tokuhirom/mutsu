# Re-exports both modules from one `sub EXPORT`, as ake does: the second
# `&ucme` wins the merge, so it must carry the first module's candidates.
use UnitClassMultiExtends::Base;
use UnitClassMultiExtends::Kid;
sub EXPORT {
    %(
        UnitClassMultiExtends::Base::EXPORT::DEFAULT::,
        UnitClassMultiExtends::Kid::EXPORT::DEFAULT::,
    )
}
unit module UnitClassMultiExtends;
