unit module ColonpairComputedEnum;

# Values a module computes: its parse runs no code, so a `:sym(...)` naming
# one of them is named when the declaration registers (#20670).
enum Opt is export ('NAWS' => 0x1F.chr, 'ECHO' => 'e' x 2);
