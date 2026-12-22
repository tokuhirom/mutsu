class NDT::DateTime {
    has Int:D $.second = 0;
    method core { DateTime.new(year => 2024, second => 0.25) }
    method who { DateTime.^name }
}
