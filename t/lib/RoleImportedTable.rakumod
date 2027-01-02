unit role RoleImportedTable;
use ImportedTable :table;
my constant %Names = do {
    my %v;
    for TABLE.pairs {
        my (Str $name, Hash $val) = .kv;
        $name .= substr(0, $_) with $name.index('-');
        %v{$name} = $val<n>;
    }
    %v;
}
method names { %Names.sort.map({ "{.key}={.value}" }).join(' ') }
