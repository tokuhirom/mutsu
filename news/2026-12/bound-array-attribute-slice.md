Slice assignment to a bound array attribute now updates the attribute even
when an unrelated caller lexical has the same name as the original bind
source. This fixes the merge test in Algorithm::Heap::Binary.
