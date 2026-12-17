use RMT::Ctx;
unit module RMT::User;
sub rmt-catch is export {
    rmt-throw();
    CATCH { when X::RMT::Err { return "caught " ~ .message } }
}
