use NamedLikeAnEnumKey;
constant Kinds = do { my enum Kinds (AA => 0, NamedLikeAnEnumKey => 5); Kinds }
class EnumKeyInDoBlock is export {
    method other { NamedLikeAnEnumKey.new.x }
    method kind  { Kinds(5).key }
}
