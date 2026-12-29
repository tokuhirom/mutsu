my enum TaggedPacking::Order is export(:Order) <Forward Backward>;
role TaggedPacking { }
role TaggedPacking[TaggedPacking::Order $order] does TaggedPacking {
    method order { $order }
}
