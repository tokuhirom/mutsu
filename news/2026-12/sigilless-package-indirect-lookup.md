An indirect package lookup such as `::wordmod::('EXPORT::DEFAULT')` can
use a sigilless lexical package as its first component. Its stash can
also be addressed when the lexical shadows a keyword such as `e`. (#20799)
