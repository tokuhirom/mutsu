my $lock := Lock.new;

my class Vault {
    has $!class is built;
    method class-name(Vault:D:) { $!class.^name }
}

# The `--> Vault:D` names the module's own lexical class; the value comes
# out of a block, as hide-methods' `$lock.protect: { ... }` does.
my sub make-vault(Mu:U $class --> Vault:D) is export {
    $lock.protect: { Vault.new(:$class) }
}

my sub make-vault-direct(--> Vault:D) is export { Vault.new(:class(Int)) }
