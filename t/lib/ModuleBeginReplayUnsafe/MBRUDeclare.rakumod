unit module MBRUDeclare;
BEGIN my %h = do { note "MBRUDeclare begin"; <a b>.map({ $_ => .uc }).hash };
BEGIN { note "MBRUDeclare begin2" }
sub mbru-declare is export { %h<a b>.join }
