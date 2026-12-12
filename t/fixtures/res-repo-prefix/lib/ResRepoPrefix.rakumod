unit module ResRepoPrefix;
sub probe(Str $key) is export {
    with %?RESOURCES{$key}.IO { 'path:' ~ .basename } else { 'empty' }
}
