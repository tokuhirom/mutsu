use Test;

# What the classes for concurrency do with arguments that they cannot use, and
# with a source that failed.
# Each expected text is what Rakudo prints.

plan 23;

{
    my @s; my $c = Channel.new; $c.send(1); $c.fail("bad"); my $r = try { react { whenever $c { @s.push($_) } };
    1 };
    is (@s, $r.defined, $!.message.contains("bad")).join(' '), '1 False True', 'a channel that failed ends the react block';
}

{
    my @s; my $c = Channel.new; $c.send(1); $c.fail("bad"); react { whenever $c { @s.push($_); QUIT { default { @s.push(.message) } } } };
    is (@s).join(' '), '1 bad', 'a QUIT phaser gets the failure of a channel';
}

{
    
    is (ThreadPoolScheduler.new(max_threads => 2).max_threads).join(' '), '2', 'max_threads of a scheduler';
}

{
    
    is (Promise.start(-> $a, $b { $a + $b }, 4, 5).result).join(' '), '9', 'Promise.start passes its arguments on';
}

{
    
    is (Lock::Async.new.lock.result).join(' '), 'True', 'the promise of a free Lock::Async';
}

{
    
    is ((1..5).hyper.serial.^name, (1..5).race.serial.^name, (1..5).hyper.map(* + 1).serial.sum).join(' '), 'Seq Seq 20', 'hyper and race become a Seq';
}

{
    my @s; supply { emit $_ for 1, 2, 1, 1, 2 }.repeated.tap({ @s.push($_) });
    is (@s).join(' '), '1 1 2', 'repeated over a supply block';
}

{
    my @s; supply { emit 1; emit 1; die "q" }.repeated.tap({ @s.push($_) }, quit => { @s.push(.message) });
    is (@s).join(' '), '1 q', 'repeated of a block that fails';
}

{
    
    is (Supply.from-list(1, 2, 11, 3, 21).repeated(as => * % 10).list.join(","), Supply.from-list(1, 2, 11, 3, 21).repeated(with => { $^a % 10 == $^b % 10 }).list.join(",")).join(' '), '11,21 11,21', 'repeated with :as and :with';
}

{
    
    throws-like { Semaphore.new }, X::AdHoc, 'Semaphore.new without a number';
}

{
    
    throws-like { Semaphore.new(-1) }, X::AdHoc, message => /invalid/, 'a negative number of permits';
}

{
    
    throws-like { Semaphore.new(1, 2) }, X::AdHoc, 'Semaphore.new with two numbers';
}

{
    
    throws-like { Promise.in("x") }, Exception, message => /"Cannot convert string to number"/, 'Promise.in takes a number';
}

{
    
    throws-like { Promise.in(NaN) }, X::Scheduler::CueInNaNSeconds, 'Promise.in refuses NaN';
}

{
    
    throws-like { ThreadPoolScheduler.new(initial_threads => 5, max_threads => 2) }, Exception, 'more threads at the start than allowed';
}

{
    
    throws-like { Promise.start({ 1 }, catch => 1) }, X::TypeCheck::Binding::Parameter, ':catch of Promise.start is code';
}

{
    
    throws-like { Supply.from-list(1).tap(5) }, X::TypeCheck::Binding::Parameter, 'Supply.tap takes code';
}

{
    
    throws-like { Supply.from-list(1).map(5) }, X::TypeCheck::Binding::Parameter, 'Supply.map takes code';
}

{
    
    throws-like { Thread.start(5) }, X::TypeCheck::Binding::Parameter, 'Thread.start takes code';
}

{
    
    throws-like { Thread.new({ 5 }) }, X::Constructor::Positional, 'Thread.new takes named arguments';
}

{
    
    throws-like { Tap.new(5) }, X::Constructor::Positional, 'Tap.new takes a block';
}

{
    
    throws-like { Supplier.new.emit(1, 2) }, Exception, 'Supplier.emit takes one value';
}

{
    
    throws-like { Channel.new.fail }, Exception, 'Channel.fail takes a reason';
}
