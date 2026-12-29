use Test;

# A `return` or `fail` in the code of a supply leaves the routine it is written
# in when that routine taps the supply. Once the routine has ended, the supply
# quits.

plan 27;

sub ret-list { supply { return 3 }.list; 5 }
is ret-list(), 3, '`return` in a `supply` read with `.list`';
sub fail-list { supply { fail 'x' }.list; 5 }
isa-ok fail-list(), Failure, '`fail` in a `supply` read with `.list`';
sub ret-tap { supply { emit 1; return 3 }.tap({;}, quit => { flunk 'no quit' }); 5 }
is ret-tap(), 3, '`return` in a tapped `supply` does not quit it';
sub fail-tap { supply { emit 1; fail 'x' }.tap({;}, quit => { flunk 'no quit' }); 5 }
isa-ok fail-tap(), Failure, '... nor does `fail`';
sub ret-await { await supply { return 3 }; 5 }
is ret-await(), 3, '`return` in an awaited `supply`';
sub fail-await { await supply { fail 'x' }; 5 }
isa-ok fail-await(), Failure, '`fail` in an awaited `supply`';
sub fail-try { try supply { emit do { try fail 'x' } }.list; 5 }
isa-ok fail-try(), Failure, '`try fail` in a `supply`';
sub fail-catch { CATCH { default { flunk 'no CATCH' } }; supply { fail 'x' }.list; 5 }
isa-ok fail-catch(), Failure, 'the CATCH of the routine does not see the `fail`';

sub ret-when { supply { whenever Supply.from-list(1) { return 3 } }.list; 5 }
is ret-when(), 3, '`return` in a `whenever` of a `supply`';
sub fail-when { supply { whenever Supply.from-list(1) { fail 'x' } }.tap({;}); 5 }
isa-ok fail-when(), Failure, '`fail` in a `whenever` of a `supply`';
sub fail-when-await { await supply { whenever Supply.from-list(1) { fail 'x' } }; 5 }
isa-ok fail-when-await(), Failure, '... of an awaited one';
sub ret-last { supply { whenever Supply.from-list(1) { LAST { return 3 } } }.tap({;}); 5 }
is ret-last(), 3, '`return` in a LAST phaser';
sub fail-last { supply { whenever Supply.from-list(1) { LAST { fail 'x' } } }.tap({;}); 5 }
isa-ok fail-last(), Failure, '`fail` in a LAST phaser';
sub ret-quit { supply { whenever supply { die 'a' } { QUIT { default { return 3 } } } }.tap({;}); 5 }
is ret-quit(), 3, '`return` in a QUIT phaser';
sub fail-quit { supply { whenever supply { die 'a' } { QUIT { default { fail 'x' } } } }.tap({;}); 5 }
is fail-quit().exception.message, 'x', '`fail` in a QUIT phaser';

sub ret-map { Supply.from-list(1, 2).map({ return 3 }).list; 5 }
is ret-map(), 3, '`return` in a `.map` block';
sub fail-map { Supply.from-list(1, 2).map({ fail 'x' }).tap({;}, quit => { flunk 'no quit' }); 5 }
isa-ok fail-map(), Failure, '`fail` in a `.map` block';
sub fail-grep { Supply.from-list(1, 2).grep({ fail 'x' }).list; 5 }
isa-ok fail-grep(), Failure, '`fail` in a `.grep` block';
sub fail-live-map { my $s = Supplier.new; $s.Supply.map({ fail 'x' }).tap({;}); $s.emit(1); 5 }
isa-ok fail-live-map(), Failure, '`fail` in a `.map` block of a live supply';
sub fail-live-when { my $s = Supplier.new; supply { whenever $s { fail 'x' } }.tap({;}); $s.emit(1); 5 }
isa-ok fail-live-when(), Failure, '`fail` in a `whenever` of a live supply';

sub made-fail { supply { fail 'x' } }
sub taps-fail { my $r; made-fail().tap({;}, quit => { $r = .message }); $r }
is taps-fail(), 'x', 'a `fail` quits the supply once its routine has ended';
sub made-ret { supply { return 3 } }
sub taps-ret { my $r; made-ret().tap({;}, quit => { $r = .^name }); $r }
is taps-ret(), 'X::ControlFlow::Return', '... and so does a `return`';
sub made-when { supply { whenever Supply.from-list(1) { return 3 } } }
sub taps-when { my $r; made-when().tap({;}, quit => { $r = .^name }); $r }
is taps-when(), 'X::ControlFlow::Return', '... also in a `whenever`';
sub lists-ret { try { made-ret().list.eager }; $!.^name }
is lists-ret(), 'X::ControlFlow::Return', '... also when read with `.list`';

sub calls-block(&b) { supply { b() }.tap({;}); 5 }
sub gives-ret { calls-block({ return 8 }); 6 }
is gives-ret(), 8, 'a `return` in a block that the supply calls leaves its own routine';
sub fails { fail 'x' }
sub sinks-failure { my $r; supply { fails(); emit 1 }.tap({;}, quit => { $r = .message }); $r }
is sinks-failure(), 'x', 'a sunk Failure in a `supply` quits it';
sub in-method { class { method m { supply { return 3 }.list; 5 } }.m }
is in-method(), 3, '`return` in a `supply` of a method';
