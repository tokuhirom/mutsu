use Test;

plan 2;

# A class stubbed before a class that calls its private methods declares its
# `trusts` only when it is completed; the call is judged against the completed
# class (#21511).
{
    my class Trusting { ... }
    my class Friend {
        method poke(Trusting $t) { $t!Trusting::secret }
    }
    my class Trusting {
        trusts Friend;
        method !secret() { 42 }
    }
    is Friend.new.poke(Trusting.new), 42, 'a stubbed my class that trusts the caller';
}

{
    class OurTrusting { ... }
    class OurFriend {
        method poke($t) { $t!OurTrusting::secret }
    }
    class OurTrusting {
        trusts OurFriend;
        method !secret() { 'ok' }
    }
    is OurFriend.new.poke(OurTrusting.new), 'ok', 'a stubbed package-scoped class';
}
