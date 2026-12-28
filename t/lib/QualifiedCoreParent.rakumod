# A lexical class named like the last part of its core parent, mentioned by the
# module's own EXPORT.
use experimental :rakuast;

my class QualifiedCoreParent::Name is RakuAST::Name { }

sub parent-names is export(:parents) {
    QualifiedCoreParent::Name.^parents(:local).map(*.^name).join(' ')
}

sub EXPORT(|) {
    my $class = QualifiedCoreParent::Name;
    BEGIN Map.new
}
