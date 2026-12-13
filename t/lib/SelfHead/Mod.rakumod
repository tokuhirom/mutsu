# A module whose own class is declared bare, under a package path whose head
# (`SelfHead`) an importer also uses for a class `SelfHead::SelfHead` (#21581).
unit module SelfHead::Mod;

class Item { method kind() { 'item' } }
