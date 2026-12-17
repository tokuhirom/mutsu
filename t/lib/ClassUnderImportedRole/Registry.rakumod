unit module ClassUnderImportedRole::Registry;
role Backend is export { method name { ... } }
my @backends;
our sub register-backend(Backend $b) is export { @backends.push: $b; $b }
our sub backend-names() is export { @backends.map(*.name).List }
