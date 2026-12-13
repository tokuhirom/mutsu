# An exported term spelled with a sigil, returning its caller's routine (the
# shape of Self::Recursion's `term:<&_>`, for a plain sub).
unit module SigilTermRecursion;
our proto term:<&me>(|) is export {*}
multi term:<&me> { callframe(1).code }
