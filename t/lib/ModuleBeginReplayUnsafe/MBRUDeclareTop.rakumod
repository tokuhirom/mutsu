BEGIN my ($s, @l) = do { note "MBRUDeclareTop begin"; "x".uc, |<p q>.map(*.uc) };
BEGIN { note "MBRUDeclareTop begin2" }
sub mbru-declare-top is export { "$s @l[]" }
